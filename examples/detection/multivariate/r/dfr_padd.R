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

# Plot the features monitored by PADD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# Instantiate the PADD detector.
# Pass chunks of 50 rows through a random network and compare the activations.
model <- dfr_padd(chunk_size = 50, sample_size = 50, threshold = 0.5, seed = 1)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events

# Print the positions where PADD detected drift.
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

# Plot the features monitored by PADD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# Instantiate the PADD detector.
# Pass chunks of 50 rows through a random network and compare the activations.
model <- dfr_padd(chunk_size = 50, sample_size = 50, threshold = 0.5, seed = 1)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events

# Print the positions where PADD detected drift.
detection[detection$type == "drift", ]

# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}
