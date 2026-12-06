# Load Heimdall and the built-in synthetic data streams.
library(daltoolbox)
library(heimdall)

# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)

# Load the synthetic streams and choose the monitored features.
data(st_drift_examples)
features <- c("serie1", "serie2")

# Simulate standardized training sequences of 32 observations with two features.
# A share p_change of them contains a change at a random position: a mean shift of
# 3 to 6 standard deviations or a 2- to 3-fold larger spread. Labels mark the
# observations after the change.
make_sequences <- function(n, seq_len = 32, p_change = 0.2) {
  x <- array(stats::rnorm(n * seq_len * 2), c(n, seq_len, 2))
  labels <- matrix(0, n, seq_len)
  for (i in which(stats::runif(n) < p_change)) {
    after <- sample(2:seq_len, 1):seq_len
    if (stats::runif(1) < 0.5) {
      x[i, after, ] <- x[i, after, ] + sample(c(-1, 1), 1) * stats::runif(1, 3, 6)
    } else {
      x[i, after, ] <- x[i, after, ] * stats::runif(1, 2, 3)
    }
    labels[i, after] <- 1
  }
  list(x = x, labels = labels)
}

train <- make_sequences(400)

# Train an ensemble of 3 change-point models and calibrate their scores.
ensemble <- cpd_ensemble_fit(train$x, train$labels, model="bce", n_models = 3, epochs = 10, learning_rate = 0.01, seed = seed)
ensemble <- cpd_calibrate(ensemble, train$x, train$labels)

# Load the stream with a mean shift.
data <- st_drift_examples$mv_vct_real_drift

# Plot the features monitored by WWAggr.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# Instantiate the WWAggr detector.
# The first 30 rows after each reset form the reference used to standardize the stream,
# the scores are compared over windows of 2 rows, and the members restart every 32 rows.
model <- dfr_wwaggr(ensemble, window_size = 2, threshold = 0.5, horizon = 32, reference_size = 30)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events

# Print the positions where WWAggr detected drift.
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

# Plot the features monitored by WWAggr.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# Instantiate the WWAggr detector.
# The first 30 rows after each reset form the reference used to standardize the stream,
# the scores are compared over windows of 2 rows, and the members restart every 32 rows.
model <- dfr_wwaggr(ensemble, window_size = 2, threshold = 0.5, horizon = 32, reference_size = 30)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events

# Print the positions where WWAggr detected drift.
detection[detection$type == "drift", ]

# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}
