# Load Heimdall and the synthetic benchmark stream.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
seed <- 1
set.seed(seed)

# Load the error stream: 1 = wrong prediction, 0 = correct prediction.
# The error rate rises from about 10% to 50% at row 250 (real drift).
data(st_drift_examples)
data <- st_drift_examples$uv_error_real_drift

# Plot the binary monitored stream used by CUSUM.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")

# Instantiate the CUSUM detector. A lower threshold (lambda = 10) reacts sooner
# to the persistent increase in errors.
model <- dfr_cusum(lambda = 10)

# Update the detector sequentially over the binary stream.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events

# Print the drift alarms produced by the detector.
detection[detection$type == "drift", ]

# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
