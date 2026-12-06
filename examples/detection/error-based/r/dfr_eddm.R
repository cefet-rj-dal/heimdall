# Load Heimdall and the built-in synthetic stream.
library(daltoolbox)
library(heimdall)

# Fix the seed so the results are reproducible.
seed <- 1
set.seed(seed)

# Load the error stream: 1 = wrong prediction, 0 = correct prediction.
# The error rate rises from about 10% to 50% at row 250 (real drift).
data(st_drift_examples)
data <- st_drift_examples$uv_error_real_drift

# Visualize the binary stream that EDDM will monitor.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")

# Instantiate the EDDM detector. A stricter drift level (out_control_level = 0.8)
# ignores the natural fluctuation of the distance between errors.
model <- dfr_eddm(out_control_level = 0.8)

# Process the stream sequentially and store each detected alarm.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events

# Print the drift alarms returned by EDDM.
detection[detection$type == "drift", ]

# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
