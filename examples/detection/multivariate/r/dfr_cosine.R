# Load Heimdall and the built-in synthetic data streams.
library(daltoolbox)
library(heimdall)

# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)

# Load the synthetic streams and choose the monitored features.
data(st_drift_examples)
features <- c("serie1", "serie2")

# Average direction of a set of observations: the mean of their unit vectors.
# Its length is close to 1 when the observations point the same way and close to 0 when they do not.
mean_direction <- function(x) {
  x <- as.matrix(x)
  colMeans(x / sqrt(rowSums(x^2)))
}

# Plot a stream on the feature plane: observations before (black) and after (red) the drift,
# with arrows from the origin for the reference direction (first 200 rows, black) and the
# direction after the drift (red). Arrow length = 20 x length of the average direction.
plot_directions <- function(x) {
  plot(x$serie1, x$serie2, col = ifelse(seq_len(nrow(x)) <= 250, "black", "red"), asp = 1,
       xlab = "serie1", ylab = "serie2")
  for (part in list(list(rows = 1:200, color = "black"), list(rows = 251:nrow(x), color = "red"))) {
    direction <- 20 * mean_direction(x[part$rows, ])
    arrows(0, 0, direction[1], direction[2], col = "white", lwd = 5, length = 0.1)
    arrows(0, 0, direction[1], direction[2], col = part$color, lwd = 2, length = 0.1)
  }
  points(0, 0, pch = 3)
}

# Plot the original mean-shift stream with its directions.
# The reference arrow is very short: the observations point in every direction.
original <- st_drift_examples$mv_vct_real_drift[, features]
print(round(mean_direction(original[1:200, ]), 2))
plot_directions(original)

# Cosine scores of the original stream: they stay near zero, before and after the drift.
scores <- fit(dfr_cosine(n_reference = 200, window_size = 50, threshold = 0.9), original)$drifter_output$score
plot(seq_along(scores), scores, ylim = c(-1.05, 1.05), xlab = "", ylab = "Cosine score")
abline(h = 0.9, lty = 3)

# Plot the shifted mean-shift stream with its directions.
# The reference arrow now points along serie1, and the arrow after the drift points elsewhere.
shifted <- original
shifted$serie1 <- shifted$serie1 + 5
print(round(mean_direction(shifted[1:200, ]), 2))
plot_directions(shifted)

# Cosine scores of the shifted stream: close to 1 before the drift and lower after it.
scores <- fit(dfr_cosine(n_reference = 200, window_size = 50, threshold = 0.9), shifted)$drifter_output$score
plot(seq_along(scores), scores, ylim = c(-1.05, 1.05), xlab = "", ylab = "Cosine score")
abline(h = 0.9, lty = 3)

# Load the stream with a mean shift and add 5 to serie1 (see the section above).
data <- st_drift_examples$mv_vct_real_drift
data$serie1 <- data$serie1 + 5

# Plot the features monitored by Cosine.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# Instantiate the Cosine detector.
# Use the first 200 rows as reference and average the scores over windows of 50 rows.
model <- dfr_cosine(n_reference = 200, window_size = 50, threshold = 0.9)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events

# Print the positions where Cosine detected drift.
detection[detection$type == "drift", ]

# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}

# Load the stream with a variance shift and add 5 to serie1 (see the section above).
data <- st_drift_examples$mv_vdp_real_drift
data$serie1 <- data$serie1 + 5

# Plot the features monitored by Cosine.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# Instantiate the Cosine detector.
# Use the first 200 rows as reference and average the scores over windows of 50 rows.
model <- dfr_cosine(n_reference = 200, window_size = 50, threshold = 0.9)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events

# Print the positions where Cosine detected drift.
detection[detection$type == "drift", ]

# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}
