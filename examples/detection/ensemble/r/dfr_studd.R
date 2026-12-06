# Load daltoolbox, Heimdall and the built-in synthetic data streams.
library(daltoolbox)
library(heimdall)

# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)

# Load the synthetic streams and choose the monitored features.
data(st_drift_examples)
features <- c("serie1", "serie2")

# Load the stream with a mean shift and turn the boolean target into class labels.
data <- st_drift_examples$mv_vct_real_drift
data$target <- factor(ifelse(data$target, "yes", "no"), levels = c("no", "yes"))

# Plot the features monitored by STUDD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# Instantiate the STUDD detector.
# Train an SVM teacher and a k-NN student on the first 150 rows, and monitor their
# disagreements with Page-Hinkley.
model <- dfr_studd(
  cla_svm("target", c("no", "yes")),
  student = cla_knn("target", c("no", "yes"), k = 5),
  detector = dfr_page_hinkley(min_instances = 10, delta = 0.001, threshold = 4),
  window_size = 150,
  seed = seed
)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, c(features, "target")])
detection <- sim$events

# Print the positions where STUDD detected drift.
detection[detection$type == "drift", ]

# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}

# Load the stream with a variance shift and turn the boolean target into class labels.
data <- st_drift_examples$mv_vdp_real_drift
data$target <- factor(ifelse(data$target, "yes", "no"), levels = c("no", "yes"))

# Plot the features monitored by STUDD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# Instantiate the STUDD detector.
# Train an SVM teacher and a k-NN student on the first 150 rows, and monitor their
# disagreements with Page-Hinkley.
model <- dfr_studd(
  cla_svm("target", c("no", "yes")),
  student = cla_knn("target", c("no", "yes"), k = 5),
  detector = dfr_page_hinkley(min_instances = 10, delta = 0.001, threshold = 4),
  window_size = 150,
  seed = seed
)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, c(features, "target")])
detection <- sim$events

# Print the positions where STUDD detected drift.
detection[detection$type == "drift", ]

# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}

print(paste("Successfull run at", Sys.time()))
