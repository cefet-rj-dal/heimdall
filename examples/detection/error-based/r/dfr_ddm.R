# Load Heimdall and the built-in synthetic data stream.
library(daltoolbox)
library(heimdall)

# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)

# Load the error stream: 1 = wrong prediction, 0 = correct prediction.
# The error rate rises from about 10% to 50% at row 250 (real drift).
data(st_drift_examples)
data <- st_drift_examples$uv_error_real_drift

# Plot the binary stream monitored by DDM.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")

# Instantiate the DDM detector. A longer warm-up (min_instances = 50) avoids
# alarms while the error-rate estimate is still based on few observations.
model <- dfr_ddm(min_instances = 50)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events

# Print the positions where DDM detected drift.
detection[detection$type == "drift", ]

# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
