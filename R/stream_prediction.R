#' @title Stream simulator for online prediction
#' @description Replays a labelled stream batch by batch through a drift-adaptation workflow
#'  ([adp_retrain()] or [adp_recurrent()]), prequentially: each batch is first predicted with the
#'  model trained on the previous batches, scored against the ground truth, and only then fitted
#'  (which is when the workflow checks for drift and may retrain). Each batch is therefore evaluated
#'  before it is learned from. It encapsulates the online-prediction and concept-management loops the
#'  examples used to hand-roll. Run it with [fit()]; read the per-batch table from `obj$results`, the
#'  aggregated metrics from `obj$summary`, and the batches where a drift fired from `obj$drifts`.
#' @param workflow A [drift_workflow()] (an [adp_retrain()] or [adp_recurrent()]).
#' @param features Character vector with the predictive feature column names.
#' @param target The class-label column name.
#' @param batch_size Number of rows per batch. A trailing partial batch is dropped.
#' @param th Decision threshold on the positive-class probability. Defaults to the workflow's own
#'  `th` when it has one, else 0.5.
#' @param metrics If `TRUE` (default), predict and score each batch (filling the confusion counts in
#'  `results` and the aggregated `summary`). If `FALSE`, only drive `fit` per batch (useful when only
#'  the drift alarms or the concept pool matter).
#' @param positive Index of the predicted-probability column counted as the positive class
#'  (default 2, the second class).
#' @return A `stream_prediction` object; run it with [fit()].
#' @examples
#' library(daltoolbox)
#' data(st_drift_examples)
#' df <- st_drift_examples$mv_real_drift
#' df$target <- factor(df$target)
#' wf <- adp_retrain(model = cla_dtree("target", levels(df$target)),
#'                   drift_method = dfr_ddm(), warmup_size = 100)
#' sim <- fit(stream_prediction(wf, features = c("serie1", "serie2"),
#'                              target = "target", batch_size = 50), df)
#' sim$summary
#' @import daltoolbox
#' @export
stream_prediction <- function(workflow, features, target, batch_size,
                              th = NULL, metrics = TRUE, positive = 2) {
  obj <- dal_base()
  obj$workflow <- workflow
  obj$features <- features
  obj$target <- target
  obj$batch_size <- as.integer(batch_size)
  obj$th <- th
  obj$metrics <- metrics
  obj$positive <- as.integer(positive)
  obj$results <- NULL
  obj$summary <- NULL
  obj$drifts <- integer()
  class(obj) <- append("stream_prediction", class(obj))
  return(obj)
}

# Internal: positive-class probability from a workflow prediction.
.sp_positive_prob <- function(preds, positive) {
  if (is.data.frame(preds)) {
    col <- if (ncol(preds) >= positive) positive else ncol(preds)
    return(as.numeric(preds[[col]]))
  }
  if (is.matrix(preds)) {
    col <- if (ncol(preds) >= positive) positive else ncol(preds)
    return(as.numeric(preds[, col]))
  }
  return(as.numeric(preds))
}

# Internal: the class levels the workflow predicts (adp_retrain or adp_recurrent).
.sp_slevels <- function(workflow) {
  slevels <- workflow$model$slevels
  if (is.null(slevels)) slevels <- workflow$method$slevels
  return(slevels)
}

#' @title Run an online-prediction stream
#' @description Replays `data` in batches through the workflow of a [stream_prediction()] object,
#'  scoring each batch prequentially (predict, then fit).
#' @param obj A [stream_prediction()] object.
#' @param data The labelled stream as a data frame holding the `features` and `target` columns.
#' @param prediction Unused; kept for compatibility with the [fit()] generic.
#' @param ... optional arguments.
#' @return The updated `stream_prediction` object, with `results` (a data frame with one row per
#'  batch: `batch`, `tp`, `fp`, `tn`, `fn`, `drifted`, `elapsed`, `accuracy`, `precision`, `recall`,
#'  `f1`, and `concept` when the workflow reports the concept that answered), `summary` (the
#'  aggregated metrics, or `NULL` when `metrics = FALSE`) and `drifts` (the 1-based batch numbers
#'  where a drift fired).
#' @examples
#' library(daltoolbox)
#' data(st_drift_examples)
#' df <- st_drift_examples$mv_real_drift
#' df$target <- factor(df$target)
#' wf <- adp_retrain(model = cla_dtree("target", levels(df$target)),
#'                   drift_method = dfr_ddm(), warmup_size = 100)
#' sim <- fit(stream_prediction(wf, features = c("serie1", "serie2"),
#'                              target = "target", batch_size = 50), df)
#' sim$results
#' @import daltoolbox
#' @export
fit.stream_prediction <- function(obj, data, prediction = NULL, ...) {
  bs <- obj$batch_size
  n_batches <- nrow(data) %/% bs
  if (n_batches == 0) {
    stop(sprintf("fit.stream_prediction: need at least batch_size=%d rows, got %d",
                 bs, nrow(data)), call. = FALSE)
  }

  wf <- obj$workflow
  th <- if (!is.null(obj$th)) obj$th else if (!is.null(wf$th)) wf$th else 0.5
  slevels <- .sp_slevels(wf)
  pos_label <- if (!is.null(slevels) && length(slevels) >= obj$positive) {
    as.character(slevels[obj$positive])
  } else {
    "1"
  }

  tp <- integer(n_batches); fp <- integer(n_batches)
  tn <- integer(n_batches); fn <- integer(n_batches)
  drifted <- logical(n_batches); elapsed <- numeric(n_batches)
  concept <- rep(NA_integer_, n_batches); has_concept <- FALSE

  for (k in seq_len(n_batches)) {
    rows <- ((k - 1L) * bs + 1L):(k * bs)
    x <- data[rows, obj$features, drop = FALSE]
    y_df <- data[rows, obj$target, drop = FALSE]
    y <- data[rows, obj$target]

    start_time <- Sys.time()
    usable <- isTRUE(obj$metrics) && (is.null(wf$fitted) || isTRUE(wf$fitted))
    if (usable) {
      preds <- predict(wf, x)
      cu <- attr(preds, "concept_uid")
      if (!is.null(cu) && !is.na(cu)) {
        concept[k] <- as.integer(cu)
        has_concept <- TRUE
      }
      prob <- .sp_positive_prob(preds, obj$positive)
      y_pred <- prob > th
      y_true <- as.character(y) == pos_label
      valid <- !is.na(y_true) & !is.na(prob)
      yp <- y_pred[valid]
      yt <- y_true[valid]
      tp[k] <- sum(yp & yt)
      fp[k] <- sum(yp & !yt)
      tn[k] <- sum(!yp & !yt)
      fn[k] <- sum(!yp & yt)
    }

    wf <- fit(wf, x, y_df)
    elapsed[k] <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
    drifted[k] <- isTRUE(wf$drifted)
  }

  m <- cm_metrics(tp, fp, tn, fn)
  results <- data.frame(
    batch = seq_len(n_batches), tp = tp, fp = fp, tn = tn, fn = fn,
    drifted = drifted, elapsed = elapsed,
    accuracy = m$accuracy, precision = m$precision, recall = m$recall, f1 = m$f1,
    stringsAsFactors = FALSE
  )
  if (has_concept) results$concept <- concept

  obj$workflow <- wf
  obj$results <- results
  obj$drifts <- which(drifted)
  if (isTRUE(obj$metrics)) {
    tot <- cm_metrics(sum(tp), sum(fp), sum(tn), sum(fn))
    obj$summary <- list(
      accuracy = tot$accuracy, precision = tot$precision,
      recall = tot$recall, f1 = tot$f1,
      drifts = length(obj$drifts), elapsed = sum(elapsed)
    )
  } else {
    obj$summary <- NULL
  }
  return(obj)
}
