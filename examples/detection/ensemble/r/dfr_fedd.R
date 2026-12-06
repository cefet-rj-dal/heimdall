# Load Heimdall and the built-in synthetic data streams.
library(daltoolbox)
library(heimdall)

# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)

# Load the synthetic streams and choose the monitored features.
data(st_drift_examples)
features <- c("serie1", "serie2")

# Load the stream with a mean shift.
data <- st_drift_examples$mv_vct_real_drift

# Plot the features monitored by FEDD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# Instantiate the FEDD detector.
# Combine an LBDD on each feature with a multivariate KLDIST. A drift is reported when the
# fuzzy votes of a majority of the members, spread over 30 observations, agree.
model <- dfr_fedd(
  list(
    lbdd_serie1 = dfr_lbdd(target_feat = "serie1", window_size = 40, alpha = 0.01),
    lbdd_serie2 = dfr_lbdd(target_feat = "serie2", window_size = 40, alpha = 0.01),
    kldist = dfr_kldist(window_size = 100, threshold = 0.1, breaks = 10)
  ),
  voting = "majority",
  tolerance = 30
)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events

# Print the positions where FEDD detected drift.
detection[detection$type == "drift", ]

# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}

# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift

# Plot the features monitored by FEDD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# Instantiate the FEDD detector.
# Combine an LBDD on each feature with a multivariate KLDIST. A drift is reported when the
# fuzzy votes of a majority of the members, spread over 30 observations, agree.
model <- dfr_fedd(
  list(
    lbdd_serie1 = dfr_lbdd(target_feat = "serie1", window_size = 40, alpha = 0.01),
    lbdd_serie2 = dfr_lbdd(target_feat = "serie2", window_size = 40, alpha = 0.01),
    kldist = dfr_kldist(window_size = 100, threshold = 0.1, breaks = 10)
  ),
  voting = "majority",
  tolerance = 30
)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events

# Print the positions where FEDD detected drift.
detection[detection$type == "drift", ]

# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}

print(paste("Successfull run at", Sys.time()))
