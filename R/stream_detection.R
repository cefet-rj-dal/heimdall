#' @title Stream simulator for drift detection
#' @description Replays a stream through a single detector one observation at a time, resetting it
#'  after each alarm, so that every drift point in the stream is found. It encapsulates the
#'  sequential detection loop the examples used to hand-roll:
#'  \preformatted{
#'  output <- list(obj = model, drift = FALSE)
#'  for (i in seq_len(nrow(serie))) {
#'    output <- update_state(output$obj, serie$serie[i])
#'    if (output$drift) output$obj <- reset_state(output$obj)
#'  }}
#'  Run it with [fit()]; read the alarms from `obj$drifts` and the per-observation log from
#'  `obj$events`.
#' @param detector A [drifter()] detector. It is reset once at the start of [fit()], so repeated
#'  runs are deterministic.
#' @param reset_on_drift If `TRUE` (default), the detector is reset after each alarm so the whole
#'  stream is scanned for every drift point; if `FALSE`, the detector keeps running after the first
#'  alarm (its sticky `drifted` flag stays set), matching a single [fit()] of the detector.
#' @return A `stream_detection` object; run it with [fit()].
#' @examples
#' library(daltoolbox)
#' data(st_drift_examples)
#' serie <- st_drift_examples$uv_virtual_drift$serie
#' sim <- fit(stream_detection(dfr_adwin(target_feat = "serie")), serie)
#' sim$drifts
#' @import daltoolbox
#' @export
stream_detection <- function(detector, reset_on_drift = TRUE) {
  obj <- dal_base()
  obj$detector <- detector
  obj$reset_on_drift <- reset_on_drift
  obj$drifts <- integer()
  obj$events <- NULL
  class(obj) <- append("stream_detection", class(obj))
  return(obj)
}

#' @title Run a detection stream
#' @description Replays `data` through the detector of a [stream_detection()] object, recording
#'  every alarm and resetting the detector after each one (unless `reset_on_drift` is `FALSE`).
#' @param obj A [stream_detection()] object.
#' @param data The stream: a numeric vector (one observation per element, for distribution-based and
#'  error-based detectors) or a data frame (one observation per row, for multivariate detectors).
#' @param prediction Unused; kept for compatibility with the [fit()] generic.
#' @param ... optional arguments.
#' @return The updated `stream_detection` object, with `drifts` (the 1-based positions where a drift
#'  fired) and `events` (a data frame with `idx`, `event` and `type`, one row per observation).
#' @examples
#' library(daltoolbox)
#' data(st_drift_examples)
#' serie <- st_drift_examples$uv_virtual_drift$serie
#' sim <- fit(stream_detection(dfr_adwin(target_feat = "serie")), serie)
#' sim$events[sim$events$type == "drift", ]
#' @import daltoolbox
#' @export
fit.stream_detection <- function(obj, data, prediction = NULL, ...) {
  is_df <- is.data.frame(data)
  n <- if (is_df) nrow(data) else length(data)
  if (n == 0) {
    stop("fit.stream_detection: 'data' must contain at least one observation", call. = FALSE)
  }

  model <- reset_state(obj$detector)
  drifts <- integer()
  idx <- integer(n)
  event <- logical(n)
  type <- character(n)

  for (i in seq_len(n)) {
    value <- if (is_df) data[i, , drop = FALSE] else data[i]
    output <- update_state(model, value)
    model <- output$obj
    d <- isTRUE(output$drift)
    if (d) {
      drifts <- c(drifts, i)
      if (obj$reset_on_drift) model <- reset_state(model)
    }
    idx[i] <- i
    event[i] <- d
    type[i] <- if (d) "drift" else ""
  }

  obj$detector <- model
  obj$drifts <- drifts
  obj$events <- data.frame(idx = idx, event = event, type = type, stringsAsFactors = FALSE)
  return(obj)
}
