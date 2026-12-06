# Load Heimdall and the synthetic example stream.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
seed <- 1
set.seed(seed)

# Load the error stream: 1 = wrong prediction, 0 = correct prediction.
# The error rate rises from about 10% to 50% at row 250 (real drift).
data(st_drift_examples)
data <- st_drift_examples$uv_error_real_drift

# Plot the binary stream that ECDD will monitor.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")

# Instantiate the ECDD detector.
model <- dfr_ecdd()

# Update the detector sequentially and store the detected alarms.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events

# Print the drift points signaled by ECDD.
detection[detection$type == "drift", ]

# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
