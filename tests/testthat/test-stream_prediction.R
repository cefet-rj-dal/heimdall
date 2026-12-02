# Tests for the stream_prediction simulator.
# Uses a real decision tree on the built-in stream, mirroring the examples.

sp_stream <- function() {
  data(st_drift_examples)
  df <- st_drift_examples$mv_real_drift
  df$target <- factor(df$target)
  df
}

sp_features <- c("serie1", "serie2")

sp_workflow <- function(drift_method, slevels) {
  adp_retrain(
    model = cla_dtree("target", slevels),
    drift_method = drift_method,
    warmup_size = 100
  )
}

test_that("stream_prediction matches the manual drift sequence", {
  df <- sp_stream()
  slevels <- levels(df$target)

  manual <- function(drift_method) {
    model <- sp_workflow(drift_method, slevels)
    bs <- 50
    nb <- nrow(df) %/% bs
    dr <- logical(nb)
    for (k in seq_len(nb)) {
      rows <- ((k - 1) * bs + 1):(k * bs)
      model <- fit(model, df[rows, sp_features, drop = FALSE], df[rows, "target", drop = FALSE])
      dr[k] <- isTRUE(model$drifted)
    }
    dr
  }

  for (mk in list(function() dfr_ddm(min_instances = 50),
                  function() dfr_passive(),
                  function() dfr_inactive())) {
    expected <- manual(mk())
    sim <- fit(
      stream_prediction(sp_workflow(mk(), slevels),
                        features = sp_features, target = "target", batch_size = 50),
      df
    )
    expect_equal(as.integer(sim$results$drifted), as.integer(expected))
  }
})

test_that("stream_prediction fills results and summary", {
  df <- sp_stream()
  sim <- fit(
    stream_prediction(sp_workflow(dfr_ddm(min_instances = 50), levels(df$target)),
                      features = sp_features, target = "target", batch_size = 50),
    df
  )

  expect_equal(nrow(sim$results), nrow(df) %/% 50)
  expect_true(all(c("batch", "tp", "fp", "tn", "fn", "drifted",
                    "accuracy", "f1") %in% names(sim$results)))
  expect_true(all(rowSums(sim$results[, c("tp", "fp", "tn", "fn")]) <= 50))
  expect_setequal(names(sim$summary),
                  c("accuracy", "precision", "recall", "f1", "drifts", "elapsed"))
  expect_true(sim$summary$accuracy >= 0 && sim$summary$accuracy <= 1)
})

test_that("stream_prediction with metrics = FALSE skips scoring", {
  df <- sp_stream()
  sim <- fit(
    stream_prediction(sp_workflow(dfr_passive(), levels(df$target)),
                      features = sp_features, target = "target",
                      batch_size = 50, metrics = FALSE),
    df
  )
  expect_null(sim$summary)
  expect_true(all(as.matrix(sim$results[, c("tp", "fp", "tn", "fn")]) == 0))
})

test_that("stream_prediction drops a trailing partial batch", {
  df <- sp_stream()[1:470, ]
  sim <- fit(
    stream_prediction(sp_workflow(dfr_inactive(), levels(sp_stream()$target)),
                      features = sp_features, target = "target", batch_size = 50),
    df
  )
  expect_equal(nrow(sim$results), 9L)
})

test_that("stream_prediction errors when there are too few rows", {
  df <- sp_stream()[1:10, ]
  expect_error(
    fit(stream_prediction(sp_workflow(dfr_inactive(), levels(sp_stream()$target)),
                          features = sp_features, target = "target", batch_size = 50), df),
    "at least batch_size"
  )
})
