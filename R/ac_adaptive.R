#' @title Adaptive model
#' @description Ancestor of the drift-adaptive predictive models. It is the common wrapper around a
#'  predictive model and a drift detector, holding the shared state (`drift_method`, `warmup_size`,
#'  `verbose`, the sticky `drifted` flag) and the shared drift step ([adaptive_detect()]). The two
#'  concrete models differ in how they adapt:
#'  \describe{
#'    \item{[adp_retrain()]}{a single model, retrained when a drift is reported (formerly `stealthy`).}
#'    \item{[adp_recurrent()]}{a repository of concepts that are stored and reused across recurring
#'      regimes (formerly `remind`).}
#'  }
#' @param drift_method The drift detector.
#' @param warmup_size Minimum number of rows before the detector runs.
#' @param verbose If `TRUE`, prints drift messages.
#' @return An `adaptive_model` object (the shared base; use [adp_retrain()] or [adp_recurrent()]).
#' @export
adaptive_model <- function(drift_method, warmup_size = 100, verbose = FALSE) {
  obj <- list()
  obj$drift_method <- drift_method
  obj$warmup_size <- warmup_size
  obj$verbose <- verbose
  obj$drifted <- FALSE
  class(obj) <- "adaptive_model"
  obj
}

#' @title Run the drift detector on a batch
#' @description The shared drift step of the adaptive models: builds the signal the detector monitors
#'  with [drifter_input()], feeds the detector, reads whether it drifted and resets it on a drift. It
#'  keeps the model wrappers from duplicating the detect-and-reset logic.
#' @param drift_method The drift detector.
#' @param ctx The context passed to [drifter_input()]: `features` (the projected batch) and, for
#'  error-based detectors, `model`, `y` and `th` (and the wrapper's `target_uni`).
#' @return A list with the updated `drift_method` (reset when it drifted), the logical `drifted`, the
#'  `rows` the monitored signal covers and the `drifter_output` produced on this batch (captured
#'  before the reset, for diagnostics).
#' @export
adaptive_detect <- function(drift_method, ctx) {
  inp <- drifter_input(drift_method, ctx)
  drift_method <- fit(drift_method, inp$value)
  drifted <- isTRUE(drift_method$drifted)
  output <- drift_method$drifter_output
  if (drifted) drift_method <- reset_state(drift_method)
  list(drift_method = drift_method, drifted = drifted, rows = inp$rows, drifter_output = output)
}
