#' @title Recurrent-concept adaptive model
#' @description Drift-adaptive classifier with concept management (the model formerly named REMIND).
#'  A concept holds a model, its
#'  preprocessors (one-hot and normalization), a data memory and a decision threshold.
#'  At every labeled batch, `fit()` runs the drift detector, lets the concept_pool keep, reuse or create
#'  a concept, and trains the active concept. `predict()` answers with the active concept or, with
#'  `check`, with the concept chosen from the batch features alone.
#'
#'  A batch is usable when at least 1% of its rows are positive. A drift on a non-usable batch
#'  postpones the adaptation: the batch only enters the data windows.
#' @param method Classifier used by every concept (e.g. `torch_cla_mlp`).
#' @param drift_method Drift detector.
#' @param model_manager Concept concept_pool: `concept_pool()` stores and reuses concepts;
#'  `concept_pool_inactive()` never reuses them (every drift creates a new concept).
#' @param memory Memory prototype: stores the data window of each concept and balances the
#'  training data of every full training (first training and retrain).
#' @param training_mode How a concept's model evolves after its first (full) training:
#'  \describe{
#'    \item{`"static"`}{never updated; the concept memory is frozen.}
#'    \item{`"retrain"`}{retrained from scratch on the concept memory at every batch.}
#'    \item{`"incremental"`}{updated with the current batch only, keeping weights and preprocessors.}
#'  }
#' @param train_size Number of rows needed to train a new concept. It is also the size of the
#'  sliding windows: the buffer of recent rows and the memory of each concept.
#' @param epochs_incremental Epochs of each incremental update. `NULL` keeps the model's `epochs`.
#' @param th Decision threshold. `NULL` (default): each concept uses the threshold in
#'  {0.05, ..., 0.95} with the highest F1 on its own memory, recomputed when its model or data
#'  change. A number fixes the threshold for every concept.
#' @param check `NULL` (default) disables the check. A `slct_psi()` object enables it: `predict()`
#'  picks, from the batch features only, the concept with the smallest ratio between its PSI and its
#'  limit; `fit()` records the PSI of each labeled batch in the check history of the active concept.
#'  The limit is the fixed `max_psi` of the object or, when `NULL`, learned from the check history
#'  (quantile `tol_quantile`). Uses also the `n_tiles` and `numerical_cols` of the object.
#' @param warmup_size Minimum number of rows to train a model, to run the drift detector and to
#'  apply the check.
#' @param history_rule Which labeled batches enter the learned limits. `"no_drift"` (default): every batch when the detector is passive, otherwise only the batches without
#'  drift. `"always"` (used in the experiments): every batch that reaches the concept_pool, whatever the detector.
#' @param check_rank How the check picks the concept: `"ratio"` (default; smallest PSI/limit) or
#'  `"psi"` (smallest PSI). Both pick a concept even above its limit (no new concept at predict time).
#' @param rare_batches Labeled batches with < 1% positives. `"keep"`: used, only the drift
#'  adaptation is postponed. `"drop"`: ignored (`fit()` returns the object unchanged).
#' @param norm_class Normalization prototype.
#' @param verbose If `TRUE`, prints drift messages.
#' @return A `adp_recurrent` object. After each `fit()` it exposes `drifted`, `trained`, `postponed`,
#'  `dropped`, `act_concept` and the times `time_drifter`, `time_adaptation`, `time_training`,
#'  `time_threshold` and `total_time`.
#' @examples
#' \dontrun{
#' library(daltoolboxdp)
#' model <- adp_recurrent(
#'  method = torch_cla_mlp("class", c("FALSE", "TRUE"), input_size = 10, hidden_sizes = 32L),
#'  drift_method = dfr_passive(),
#'  model_manager = concept_pool(slct_psi(n_tiles = 5), evt_least_used(), n_slots = 20),
#'  memory = memory_undersampling(),
#'  training_mode = "incremental",
#'  train_size = 5000,
#'  epochs_incremental = 5,
#'  check = slct_psi(n_tiles = 5, tol_quantile = 0.8)
#' )
#' }
#' @import daltoolbox
#' @import stats
#' @importFrom caret dummyVars
#' @export
adp_recurrent <- function(method, drift_method, model_manager = concept_pool_inactive(),
                   memory = memory_basic(),
                   training_mode = c("static", "retrain", "incremental"),
                   train_size, epochs_incremental = NULL, th = NULL, check = NULL,
                   warmup_size = 100, rare_batches = c("keep", "drop"),
                   history_rule = c("no_drift", "always"), check_rank = c("ratio", "psi"),
                   norm_class = daltoolbox::zscore(), verbose = FALSE) {
  stopifnot(is.numeric(train_size), length(train_size) == 1, train_size > 0)
  if (!is.null(check) && !inherits(check, "slct_psi"))
    stop("check must be NULL or a slct_psi() object")
  
  obj <- dal_base()
  obj$method <- method
  obj$drift_method <- drift_method
  obj$model_manager <- model_manager
  obj$memory <- memory
  obj$training_mode <- match.arg(training_mode)
  obj$train_size <- as.integer(train_size)
  obj$epochs_incremental <- epochs_incremental
  obj$th <- th
  if (!is.null(check)) check$key <- "check_psi"   # own history, independent of the selector
  obj$check <- check
  obj$warmup_size <- warmup_size
  obj$rare_batches <- match.arg(rare_batches)
  obj$history_rule <- match.arg(history_rule)
  obj$rank_check <- match.arg(check_rank)   # not "check_*": obj$check (NULL) would partially match it
  obj$norm_model <- norm_class
  obj$verbose <- verbose
  
  obj$buffer <- list(x = NULL, y = NULL)   # most recent rows, used to train new concepts
  obj$n_created <- 0L
  obj$act_concept <- remind_concept(memory)
  obj$fallback_concept <- NULL             # answers predict() while a new concept has no model
  
  obj$drifted <- obj$trained <- obj$postponed <- obj$dropped <- FALSE
  obj$time_drifter <- obj$time_adaptation <- obj$time_training <- obj$time_threshold <-
    obj$total_time <- NA_real_
  
  class(obj) <- "adp_recurrent"
  obj
}

#' @title REMIND (deprecated name)
#' @description Deprecated alias of [adp_recurrent()]. `remind` was the dissertation name of the
#'  recurrent-concept adaptive model; use [adp_recurrent()] instead.
#' @param ... Arguments passed to [adp_recurrent()].
#' @return An `adp_recurrent` object.
#' @export
remind <- function(...) {
  adp_recurrent(...)
}

#' @noRd
#' @description Empty concept. `uid` is assigned at its first training; `slot` is the concept_pool slot
#'  it came from (0 = new); `history` keeps the learned limits and `cache` the selector's state.
remind_concept <- function(memory) {
  list(model = NULL, uid = NA_integer_, memory = memory, qty = 0, slot = 0,
       oh_model = NULL, norm_model = NULL, history = list(), cache = list(),
       version = list(data = 0, model = 0), th = 0.5, th_version = NULL)
}


# =============================================================================
# fit and predict
# =============================================================================

#' @export
fit.adp_recurrent <- function(obj, x, y, ...) {
  start <- proc.time()[["elapsed"]]
  obj$time_drifter <- obj$time_adaptation <- obj$time_training <- obj$time_threshold <- NA_real_
  obj$drifted <- obj$trained <- obj$postponed <- obj$dropped <- FALSE
  
  target <- y[, 1]
  if (is.factor(target)) target <- as.logical(target)
  usable <- mean(target) >= 0.01
  
  # Batch with < 1% positives: set aside without a model; ignored with "drop".
  if (!usable && (is.null(obj$act_concept$model) || obj$rare_batches == "drop")) {
    obj$postponed <- TRUE
    obj$dropped <- obj$rare_batches == "drop"
    obj$total_time <- proc.time()[["elapsed"]] - start
    return(obj)
  }
  
  # 1. Drift detection
  obj <- remind_drift(obj, x, y)
  
  # 2. Concept management (keep, reuse or create)
  t0 <- proc.time()[["elapsed"]]
  if (obj$drifted && !usable) {
    if (obj$verbose) message("REMIND: drift on a batch with < 1% positives, adaptation postponed")
    obj$postponed <- TRUE
  } else {
    if (obj$drifted && obj$verbose) message("REMIND detected a drift")
    obj <- remind_manage(obj, x, y)
  }
  obj$time_adaptation <- proc.time()[["elapsed"]] - t0
  
  # 3. Training and decision threshold
  obj <- remind_train(obj, x, y, usable)
  t0 <- proc.time()[["elapsed"]]
  obj$act_concept <- remind_threshold(obj, obj$act_concept)
  obj$time_threshold <- proc.time()[["elapsed"]] - t0
  
  # 4. Check history: the concept chosen with the labels records the PSI of the batch.
  if (!is.null(obj$check) && !obj$postponed && !is.null(obj$act_concept$model))
    obj$act_concept <- update_concept(obj$check, obj$act_concept, x, y)
  
  obj$total_time <- proc.time()[["elapsed"]] - start
  obj
}

#' @title Predict with REMIND
#' @param object A `adp_recurrent` object.
#' @param data Batch of features.
#' @param ... Not used.
#' @param type `"prob"` (default): class probabilities. `"class"`: logical vector with the
#'  positive-class decision, using the threshold of the concept that answers.
#' @return Predictions with the attributes `concept_uid` (concept that answered) and `check_ratio`
#'  (its PSI/limit ratio when chosen by the check, `NA` otherwise).
#' @export
predict.adp_recurrent <- function(object, data, type = c("prob", "class"), ...) {
  type <- match.arg(type)
  concept <- object$act_concept
  ratio <- NA_real_
  
  # Check: among the active and the stored concepts, the one with the smallest PSI/limit ratio
  # answers. Nothing is changed in the object; fit() applies the decision when the labels arrive.
  if (!is.null(object$check) && nrow(data) >= object$warmup_size) {
    chk <- object$check
    stored <- Filter(function(cn) !is.null(cn$model), object$model_manager$concept_storage)
    cands <- c(if (!is.null(concept$model)) list(concept), stored)
    cands <- cands[!duplicated(vapply(cands, function(cn) as.integer(cn$uid), integer(1)))]
    no_history <- is.null(chk$max_psi) &&
      all(vapply(cands, function(cn) length(cn$history[[chk$key]]) == 0, logical(1)))
    
    vals <- vapply(seq_along(cands), function(i) {
      psi <- slct_psi_mean(data, cands[[i]]$memory$X, chk$numerical_cols, chk$n_tiles)
      if (is.na(psi)) return(c(Inf, Inf))
      if (no_history) return(c(psi, 0))   # start of the stream: no evidence against the active concept
      limit <- slct_history_limit(cands, i, chk$key, chk$max_psi, chk$tol_quantile)
      c(psi, if (limit > 0) psi / limit else if (psi == 0) 0 else Inf)
    }, numeric(2))
    ratios <- vals[2, ]
    crit <- if (identical(object$rank_check, "psi")) vals[1, ] else ratios
    
    if (any(is.finite(crit))) {
      best <- which.min(crit)
      concept <- cands[[best]]
      ratio <- ratios[best]
    }
  }
  
  if (is.null(concept$model) && !is.null(object$fallback_concept$model))
    concept <- object$fallback_concept
  
  if (is.null(concept$model)) {
    if (type == "class") {
      out <- rep(FALSE, nrow(data))
    } else {
      levels <- object$method$slevels
      out <- as.data.frame(matrix(FALSE, nrow = nrow(data), ncol = length(levels)))
      names(out) <- levels
    }
    attr(out, "concept_uid") <- NA_integer_
    attr(out, "check_ratio") <- NA_real_
    return(out)
  }
  
  prob <- predict(concept$model, remind_preprocess(concept, data))
  out <- if (type == "prob") prob else prob[, 2] > concept$th
  attr(out, "concept_uid") <- as.integer(concept$uid)
  attr(out, "check_ratio") <- ratio
  out
}


# =============================================================================
# Steps of fit
# =============================================================================

#' @noRd
#' @description Feeds the drift detector with the input its family expects (errors, a univariate
#'  summary or the normalized features). Runs only when the active concept has a model and enough
#'  data.
remind_drift <- function(obj, x, y) {
  concept <- obj$act_concept
  if (is.null(concept$model) || NROW(concept$memory$X) < obj$warmup_size) return(obj)
  
  start <- proc.time()[["elapsed"]]
  x_oh <- remind_preprocess(concept, x, normalize = FALSE)
  norm_x_oh <- transform(concept$norm_model, x_oh)
  
  dm <- obj$drift_method
  ctx <- list(features = norm_x_oh, model = concept$model, y = y, th = concept$th)
  obj$drift_method <- fit(dm, drifter_input(dm, ctx)$value)
  obj$time_drifter <- proc.time()[["elapsed"]] - start
  
  if (isTRUE(obj$drift_method$drifted)) {
    obj$drift_method <- reset_state(obj$drift_method)
    obj$drifted <- TRUE
  }
  obj
}

#' @noRd
#' @description Called at every batch. On drift, stores the active concept and asks the concept_pool for
#'  a stored concept similar to the batch (or starts a new one). Before and after this decision,
#'  the concept_pool updates the learned limits of the active concept (see `history_order` in
#'  `concept_pool()`). With `history_rule = "no_drift"`, a batch flagged by a real detector never enters
#'  these histories; with `"always"`, every batch that reaches the concept_pool does.
remind_manage <- function(obj, x, y) {
  record <- identical(obj$history_rule, "always") ||
    !(obj$drifted && !inherits(obj$drift_method, "dfr_passive"))
  
  obj$act_concept <- update_concept(obj$model_manager, obj$act_concept, x, y, stage = "before",
                                    record = record, training_mode = obj$training_mode)
  
  if (obj$drifted) {
    previous <- obj$act_concept
    obj$model_manager <- add_concept(obj$model_manager, previous)
    res <- check_concept(obj$model_manager, x, y)
    obj$model_manager <- res$mm
    obj$act_concept <- if (is.null(res$sc)) remind_concept(obj$memory) else res$sc
    if (is.null(obj$act_concept$model) && !is.null(previous$model))
      obj$fallback_concept <- previous
  }
  
  obj$act_concept <- update_concept(obj$model_manager, obj$act_concept, x, y, stage = "after",
                                    record = record, training_mode = obj$training_mode)
  obj
}

#' @noRd
#' @description Updates the data windows and the model of the active concept.
#'  Without a model: full training on the buffer (every mode). With a model, `training_mode`
#'  decides: static (nothing), retrain (full training on the concept memory) or incremental
#'  (update with the current batch only, when it is usable).
remind_train <- function(obj, x, y, usable) {
  push <- function(win) {
    win$x <- rbind(win$x, x)
    win$y <- rbind(win$y, y)
    n <- nrow(win$x)
    if (n > obj$train_size) {
      keep <- (n - obj$train_size + 1):n
      win$x <- win$x[keep, , drop = FALSE]
      win$y <- win$y[keep, , drop = FALSE]
    }
    win
  }
  
  concept <- obj$act_concept
  is_new <- is.null(concept$model)
  mode <- obj$training_mode
  
  # 1. Data
  if (!is_new && mode != "static") {
    win <- push(list(x = concept$memory$X, y = concept$memory$y))
    concept$memory <- fit(obj$memory, win$x, win$y)
    concept$version$data <- concept$version$data + 1
  }
  obj$buffer <- push(obj$buffer)
  concept$qty <- concept$qty + 1
  obj$act_concept <- concept
  
  # 2. Model
  if (!is_new && mode == "static") return(obj)
  start <- proc.time()[["elapsed"]]
  
  if (!is_new && mode == "incremental") {
    if (!usable) return(obj)
    model <- concept$model
    if (!is.null(obj$epochs_incremental)) model$epochs <- obj$epochs_incremental
    concept$model <- fit(model, cbind(remind_preprocess(concept, x), y))
    concept$version$model <- concept$version$model + 1
    
  } else {
    if (is_new && NROW(obj$buffer$x) < obj$train_size) return(obj)
    if (is_new && identical(obj$model_manager$history_init, "blocks") && obj$train_size < 2 * NROW(x))
      stop("history_init = 'blocks' requires train_size >= 2 x batch size")
    mem <- if (is_new) fit(obj$memory, obj$buffer$x, obj$buffer$y) else concept$memory
    concept$oh_model <- caret::dummyVars(" ~ .", data = mem$X)
    x_oh <- data.frame(predict(concept$oh_model, newdata = mem$X))
    concept$oh_model$feat_names <- names(x_oh)
    train <- memory_balance(obj$memory, x_oh, mem$y)   # balanced after one-hot: numeric only
    if (nrow(train$X) < obj$warmup_size) return(obj)
    concept$norm_model <- fit(obj$norm_model, train$X)
    concept$model <- fit(obj$method, cbind(transform(concept$norm_model, train$X), train$y))
    
    if (is_new) {
      concept$memory <- mem
      concept$history <- list()
      concept$cache <- list()
      # trainer: called by slct_error_metrics and slct_ae (init_blocks = TRUE); the PSI selectors ignore it.
      concept <- init_history(obj$model_manager, concept, NROW(x),
                              trainer = function(xt, yt) remind_fit_concept(obj, xt, yt))
      if (!is.null(obj$check) && identical(obj$model_manager$history_init, "blocks"))
        concept <- init_history(obj$check, concept, NROW(x))
      concept$version <- list(data = 0, model = 0)
      obj$n_created <- obj$n_created + 1L
      concept$uid <- obj$n_created
    } else {
      concept$version$model <- concept$version$model + 1
    }
    obj$fallback_concept <- NULL
  }
  
  obj$act_concept <- concept
  obj$trained <- TRUE
  obj$time_training <- proc.time()[["elapsed"]] - start
  obj
}

#' @noRd
#' @description Trains a stand-alone concept on (x, y) with the same steps as a new concept in
#'  `remind_train()`: memory, one-hot, balancing, normalization, model and decision threshold.
#'  Used only by the leave-one-block-out start of the error tolerance
#'  (`slct_error_metrics(init_blocks = TRUE)`). NULL when the balanced data has fewer rows than
#'  `warmup_size`.
remind_fit_concept <- function(obj, x, y) {
  concept <- remind_concept(obj$memory)
  concept$memory <- fit(obj$memory, x, y)
  concept$oh_model <- caret::dummyVars(" ~ .", data = concept$memory$X)
  x_oh <- data.frame(predict(concept$oh_model, newdata = concept$memory$X))
  concept$oh_model$feat_names <- names(x_oh)
  train <- memory_balance(obj$memory, x_oh, concept$memory$y)
  if (nrow(train$X) < obj$warmup_size) return(NULL)
  concept$norm_model <- fit(obj$norm_model, train$X)
  concept$model <- fit(obj$method, cbind(transform(concept$norm_model, train$X), train$y))
  remind_threshold(obj, concept)
}

#' @noRd
#' @description Sets the decision threshold of a concept. Fixed `obj$th` when given; otherwise the
#'  threshold in {0.05, ..., 0.95} with the highest F1 of the concept's model on its memory. The
#'  F1-optimal threshold depends on the model: it is half the attainable F1 for calibrated
#'  probabilities (Lipton et al., 2014) and rises when the model is trained on rebalanced data,
#'  which multiplies the odds by (1 - pi) / pi (Elkan, 2001). Recomputed only when the concept's
#'  model or data change (`version`).
remind_threshold <- function(obj, concept) {
  if (!is.null(obj$th)) {
    concept$th <- obj$th
    return(concept)
  }
  if (is.null(concept$model) || identical(concept$th_version, concept$version)) return(concept)
  
  d <- concept$memory
  truth <- as.logical(d$y[, 1])
  if (!any(truth, na.rm = TRUE)) return(concept)
  
  score <- predict(concept$model, remind_preprocess(concept, d$X))[, 2]
  grid <- seq(0.05, 0.95, by = 0.05)
  f1 <- sapply(grid, function(t) 2 * sum(score > t & truth) / (sum(score > t) + sum(truth)))
  concept$th <- grid[which.max(f1)]
  concept$th_version <- concept$version
  concept
}


# =============================================================================
# Preprocessing
# =============================================================================

#' @noRd
#' @description Applies the concept's one-hot encoder (categories absent from `x` become zero
#'  columns) and, optionally, its normalization.
remind_preprocess <- function(concept, x, normalize = TRUE) {
  feats <- concept$oh_model$feat_names
  x_oh <- data.frame(predict(concept$oh_model, newdata = x))
  missing <- setdiff(feats, names(x_oh))
  if (length(missing) > 0) x_oh[missing] <- 0
  x_oh <- x_oh[, feats, drop = FALSE]
  if (normalize) transform(concept$norm_model, x_oh) else x_oh
}
