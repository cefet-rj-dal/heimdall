# Tests for the stream_detection simulator.

manual_detection <- function(detector, stream) {
  out <- list(obj = detector, drift = FALSE)
  d <- integer()
  for (i in seq_len(length(stream))) {
    out <- update_state(out$obj, stream[i])
    if (isTRUE(out$drift)) {
      d <- c(d, i)
      out$obj <- reset_state(out$obj)
    }
  }
  d
}

test_that("stream_detection matches the manual detection loop (univariate)", {
  data(st_drift_examples)
  serie <- st_drift_examples$uv_virtual_drift$serie

  manual <- manual_detection(dfr_adwin(target_feat = "serie"), serie)
  sim <- fit(stream_detection(dfr_adwin(target_feat = "serie")), serie)

  expect_equal(as.integer(sim$drifts), as.integer(manual))
  expect_gt(length(manual), 0)
})

test_that("stream_detection builds a consistent events frame", {
  data(st_drift_examples)
  serie <- st_drift_examples$uv_virtual_drift$serie
  sim <- fit(stream_detection(dfr_adwin(target_feat = "serie")), serie)

  expect_equal(names(sim$events), c("idx", "event", "type"))
  expect_equal(nrow(sim$events), length(serie))

  drift_rows <- sim$events[sim$events$event, ]
  expect_equal(drift_rows$idx, sim$drifts)
  expect_true(all(drift_rows$type == "drift"))
  expect_true(all(sim$events[!sim$events$event, "type"] == ""))
})

test_that("stream_detection with reset_on_drift = FALSE stays sticky", {
  data(st_drift_examples)
  serie <- st_drift_examples$uv_virtual_drift$serie
  sim <- fit(
    stream_detection(dfr_adwin(target_feat = "serie"), reset_on_drift = FALSE),
    serie
  )
  expect_true(isTRUE(sim$detector$drifted))
})

test_that("stream_detection rejects an empty stream", {
  expect_error(
    fit(stream_detection(dfr_adwin(target_feat = "serie")), numeric(0)),
    "at least one observation"
  )
})
