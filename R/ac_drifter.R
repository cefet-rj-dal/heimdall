#' @title Drifter
#' @description Ancestor class for drift detection.
#'
#' Every detector in the package follows the same contract:
#' \itemize{
#' \item `update_state(obj, value)` returns a list with the updated object
#' (`obj`) and a logical flag (`drift`) telling whether a drift was detected
#'** in that call**;
#' \item `obj$drifted` is sticky: it stays `TRUE` after the first detection
#' until `reset_state()` is called;
#' \item `reset_state(obj)` returns the detector to its initial state;
#' \item `obj$drifter_output` holds the per-observation diagnostics produced by
#' the last call to `fit()`, one row per observation; rows are `NA` when the
#' detector reported nothing for that observation (for example while its window
#' is filling, or for a skipped missing value).
#' }
#' @return Drifter object
#' @examples
#' model <- drifter()
#' model$drifted
#' @import daltoolbox
#' @export
drifter <- function() {
  obj <- dal_base()
  obj$drifted <- FALSE
  obj$state <- list()
  obj$last_drifter_output <- NULL
  obj$drifter_output <- NULL
  class(obj) <- append("drifter", class(obj))
  return(obj)
}

#' @title Reset State
#' @description Reset Drifter State
#' @param obj Drifter object
#' @return updated Drifter object
#' @examples
#' model <- dfr_ddm()
#' model <- reset_state(model)
#' model$drifted
#' @export
reset_state <- function(obj) {
  UseMethod("reset_state")
}

#' @title Update State
#' @description Update Drifter State with a new observation.
#' @param obj Drifter object
#' @param value a value that represents a processed batch
#' @param ... optional arguments
#' @return a list with two elements: `obj`, the updated Drifter object, and
#' `drift`, a logical flag indicating whether a drift was detected in this call
#' @examples
#' model <- dfr_ddm()
#' output <- update_state(model, 0)
#' output$drift
#' @export
update_state <- function(obj, value, ...) {
  UseMethod("update_state")
}

#' @export
reset_state.drifter <- function(obj) {
  obj$drifted <- FALSE
  obj$state <- list()
  obj$last_drifter_output <- NULL
  obj$drifter_output <- NULL
  return(obj)
}

#' @export
update_state.drifter <- function(obj, value, ...) {
  return(list(obj = obj, drift = obj$drifted))
}

#' @title Process Batch
#' @description Process Batch
#' @param obj Drifter object
#' @param data data batch in data frame format
#' @param prediction prediction batch as vector format. Optional and unused by
#' the default method; it is kept for compatibility with detectors that need the
#' model output.
#' @param ... optional arguments
#' @return updated Drifter object
#' @examples
#' library(daltoolbox)
#' model <- dfr_inactive()
#' model <- fit(model, data.frame(serie = 1:10))
#' model$drifted
#' @export
fit.drifter <- function(obj, data, prediction = NULL, ...) {
  return(obj)
}

#' @title Drifter monitoring input
#' @description Builds the signal a detector monitors from a prepared batch, so
#' that model wrappers (such as [adp_retrain()] and [adp_recurrent()]) feed every detector
#' family the same way, without branching on the detector's class. Each family
#' implements its own method; a new detector inherits the right behaviour by
#' belonging to a family (`error_based`, `dist_based`, `mv_dist_based`,
#' `multi_criteria`) or falls back to the default, which feeds the whole batch
#' (this also covers the `dummy` baselines `dfr_passive()` and `dfr_inactive()`,
#' whose own `update_state()` decides whether a drift is reported).
#' @param obj Drifter object.
#' @param ctx A list with the prepared batch and the prediction context:
#' `features` (the one-hot encoded, normalized batch) and, for error-based
#' detectors, `model`, `y` (labels) and `th` (threshold). A wrapper may set
#' `target_uni = TRUE` so a univariate distance detector monitors the binary
#' label instead of a feature.
#' @return A list with `value`, the signal passed to `fit()`, and `rows`, the
#' indices of the batch rows that `value` covers (every row, except error-based
#' detectors, which skip rows without a prediction).
#' @examples
#' ctx <- list(features = data.frame(a = rnorm(10), b = rnorm(10)))
#' drifter_input(dfr_inactive(), ctx)$rows
#' @export
drifter_input <- function(obj, ctx) {
  UseMethod("drifter_input")
}

#' @export
drifter_input.drifter <- function(obj, ctx) {
  list(value = ctx$features, rows = seq_len(nrow(ctx$features)))
}

#' @export
drifter_input.error_based <- function(obj, ctx) {
  y_pred <- predict(ctx$model, ctx$features)[, 2] > ctx$th
  err <- as.logical(ctx$y[, 1]) != y_pred
  rows <- which(!is.na(err))
  list(value = err[rows], rows = rows)
}

#' @export
drifter_input.dist_based <- function(obj, ctx) {
  if (is.null(obj$target_feat)) {
    value <- rowMeans(ctx$features)
  } else if (isTRUE(ctx$target_uni)) {
    value <- as.numeric(.as_binary(ctx$y[, 1], "y"))
  } else {
    value <- ctx$features[, obj$target_feat]
  }
  list(value = value, rows = seq_len(nrow(ctx$features)))
}

#' @title Dummy Drifter sub-class
#' @description Ancestor class for the baseline detectors that ignore the
#' monitored signal, `dfr_inactive()` and `dfr_passive()`.
#' @return Drifter object
#' @examples
#' obj <- dummy()
#' class(obj)
#' @export
dummy <- function() {
  obj <- drifter()
  class(obj) <- append("dummy", class(obj))
  return(obj)
}

#' @title Inactive dummy detector
#' @description Implements a dummy detector that never reports a drift. Useful
#' as a lower baseline when evaluating adaptation strategies.
#' @return Drifter object
#' @examples
#' model <- dfr_inactive()
#' output <- update_state(model, 1)
#' output$drift
#' @export
dfr_inactive <- function() {
  obj <- dummy()
  obj$state <- list()

  obj$drifted <- FALSE
  class(obj) <- append("dfr_inactive", class(obj))
  return(obj)
}

#' @export
update_state.dfr_inactive <- function(obj, value, ...) {
  obj$last_drifter_output <- NULL
  return(list(obj = obj, drift = FALSE))
}

#' @export
fit.dfr_inactive <- function(obj, data, ...) {
  if (is.data.frame(data) || is.matrix(data)) {
    return(.fit_row_stream(obj, data))
  }
  return(.fit_vector_stream(obj, data))
}

#' @export
reset_state.dfr_inactive <- function(obj) {
  obj$drifted <- FALSE
  obj$last_drifter_output <- NULL
  obj$drifter_output <- NULL
  return(obj)
}

#' @title Passive dummy detector
#' @description Implements a dummy detector that always reports a drift. Useful
#' as an upper baseline, since it forces the model to be retrained at every
#' batch.
#' @return Drifter object
#' @examples
#' model <- dfr_passive()
#' output <- update_state(model, 1)
#' output$drift
#' @export
dfr_passive <- function() {
  obj <- dummy()
  obj$state <- list()

  obj$drifted <- FALSE

  class(obj) <- append("dfr_passive", class(obj))
  return(obj)
}

#' @export
update_state.dfr_passive <- function(obj, value, ...) {
  obj$last_drifter_output <- NULL
  obj$drifted <- TRUE
  return(list(obj = obj, drift = TRUE))
}

#' @export
fit.dfr_passive <- function(obj, data, ...) {
  if (is.data.frame(data) || is.matrix(data)) {
    return(.fit_row_stream(obj, data))
  }
  return(.fit_vector_stream(obj, data))
}

#' @export
reset_state.dfr_passive <- function(obj) {
  obj$drifted <- FALSE
  obj$last_drifter_output <- NULL
  obj$drifter_output <- NULL
  return(obj)
}

#' @title Error Based Drifter sub-class
#' @description Implements Error Based drift detectors. These detectors monitor
#' the residuals of a predictive model, where `1` (or `TRUE`) means a wrong
#' prediction and `0` (or `FALSE`) a correct one. Missing values are treated as
#' correct predictions.
#' @return Drifter object
#' @examples
#' obj <- error_based()
#' class(obj)
#' @export
error_based <- function() {
  obj <- drifter()
  class(obj) <- append("error_based", class(obj))
  return(obj)
}

#' @title Distribution Based Drifter sub-class
#' @description Implements univariate Distribution Based drift detectors. These
#' detectors monitor a single numeric feature; missing observations are skipped
#' instead of being imputed.
#' @param target_feat Feature to be monitored.
#' @return Drifter object
#' @examples
#' obj <- dist_based(target_feat = "serie")
#' obj$target_feat
#' @export
dist_based <- function(target_feat) {
  .check_target_feat(target_feat)
  obj <- drifter()
  obj$target_feat <- target_feat
  class(obj) <- append("dist_based", class(obj))
  return(obj)
}

#' @title Multivariate Distribution Based Drifter sub-class
#' @description Implements Multivariate Distribution Based drift detectors.
#' These detectors consume one row of a data frame at a time and monitor its
#' numeric columns.
#' @param target_feat Names of the columns to be monitored. `NULL` (the default)
#' monitors every numeric column.
#' @return Drifter object
#' @examples
#' obj <- mv_dist_based(target_feat = c("serie1", "serie2"))
#' obj$target_feat
#' @export
mv_dist_based <- function(target_feat = NULL) {
  .check_target_feat(target_feat, multiple = TRUE)
  obj <- drifter()
  obj$target_feat <- target_feat
  class(obj) <- append("mv_dist_based", class(obj))
  return(obj)
}

#' @title Multi Criteria Drifter sub-class
#' @description Combines the output of several drift detectors into a single
#' decision.
#' @param drifter_list Named list of drifters to combine. Every element must
#' inherit from either `dist_based` or `mv_dist_based`.
#' @param combination How the drifters will be combined. One of `'or'`
#' (default), `'and'` or `'fuzzy'`.
#' @param fuzzy_window Number of observations during which a detection is
#' still taken into account by the `'and'` and `'fuzzy'` combinations.
#' @details
#' \itemize{
#' \item `'or'` reports a drift as soon as any detector does;
#' \item `'and'` reports a drift when every detector has reported one within
#' the last `fuzzy_window` observations;
#' \item `'fuzzy'` gives each detection a weight that decays linearly from 1 to
#' 0 over `fuzzy_window` observations, and reports a drift when the sum of the
#' weights exceeds half the number of detectors.
#' }
#' After a combined drift is reported, the past detections are forgotten, so a
#' single change is reported once. Detectors with a `target_feat` receive that
#' column of each row; the other univariate detectors receive the row mean.
#'
#' `obj$detections` counts the drifts reported by each detector and
#' `obj$last_drifts` holds their decisions on the last observation.
#' @return Drifter object
#' @examples
#' library(daltoolbox)
#' library(heimdall)
#'
#' set.seed(1)
#' data <- data.frame(serie = c(stats::rnorm(100), stats::rnorm(100, mean = 10)))
#'
#' model <- dfr_multi_criteria(
#'   drifter_list = list(
#'     ph = dfr_page_hinkley(),
#'     ph_sensitive = dfr_page_hinkley(threshold = 10)
#'   ),
#'   combination = "or"
#' )
#'
#' model <- fit(model, data)
#' model$drifted
#' model$detections
#' @export
dfr_multi_criteria <- function(drifter_list, combination = "or", fuzzy_window = 10) {
  combination <- match.arg(combination, c("or", "and", "fuzzy"))

  if (!is.list(drifter_list) || (length(drifter_list) == 0L)) {
    stop("drifter_list must be a non-empty list of drifters", call. = FALSE)
  }
  if (is.null(names(drifter_list)) || any(names(drifter_list) == "")) {
    names(drifter_list) <- paste0("drifter_", seq_along(drifter_list))
  }
  supported <- vapply(
    drifter_list,
    function(d) any(c("dist_based", "mv_dist_based") %in% class(d)),
    logical(1)
  )
  if (!all(supported)) {
    stop(
      sprintf(
        "drifter_list elements must inherit from 'dist_based' or 'mv_dist_based'; offending elements: %s",
        paste(names(drifter_list)[!supported], collapse = ", ")
      ),
      call. = FALSE
    )
  }
  .check_positive_integer(fuzzy_window, "fuzzy_window", min_value = 1L)

  obj <- drifter()
  obj$drifter_list <- drifter_list
  obj$combination <- combination
  obj$fuzzy_window <- fuzzy_window
  obj$detections <- stats::setNames(integer(length(drifter_list)), names(drifter_list))
  obj$last_drifts <- stats::setNames(logical(length(drifter_list)), names(drifter_list))

  state <- list()
  state$drifter_list <- drifter_list
  # Number of observations since the last detection of each drifter.
  state$age <- stats::setNames(rep(Inf, length(drifter_list)), names(drifter_list))

  obj$state <- state

  obj$drifted <- FALSE
  class(obj) <- append("multi_criteria", class(obj))
  return(obj)
}

#' @export
update_state.multi_criteria <- function(obj, value, ...) {
  state <- obj$state

  drifts <- obj$last_drifts
  for (dft in names(state$drifter_list)) {
    detector <- state$drifter_list[[dft]]

    if (("dist_based" %in% class(detector)) && is.null(detector$target_feat)) {
      drifter_output <- update_state(detector, mean(as.numeric(unlist(value)), na.rm = TRUE))
    } else {
      drifter_output <- update_state(detector, value)
    }

    state$drifter_list[[dft]] <- drifter_output$obj
    drifts[[dft]] <- drifter_output$drift
  }
  obj$last_drifts <- drifts
  obj$detections <- obj$detections + drifts
  obj$last_drifter_output <- drifts

  state$age <- state$age + 1
  state$age[drifts] <- 0

  has_drift <- switch(obj$combination,
    or = any(drifts),
    and = all(state$age < obj$fuzzy_window),
    fuzzy = sum(pmax(0, (obj$fuzzy_window - state$age) / obj$fuzzy_window)) > (length(drifts) / 2)
  )

  if (has_drift) {
    state$age[] <- Inf
    obj$drifted <- TRUE
  }
  obj$state <- state
  return(list(obj = obj, drift = has_drift))
}

#' @export
fit.multi_criteria <- function(obj, data, ...) {
  return(.fit_row_stream(obj, data, output_names = names(obj$drifter_list)))
}

#' @export
reset_state.multi_criteria <- function(obj) {
  obj <- dfr_multi_criteria(
    drifter_list = obj$drifter_list,
    combination = obj$combination,
    fuzzy_window = obj$fuzzy_window
  )
  return(obj)
}
