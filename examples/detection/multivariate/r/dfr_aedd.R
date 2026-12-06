# Load Heimdall and the built-in synthetic data streams.
library(daltoolbox)
library(daltoolboxdp)
library(heimdall)

# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)

# Load the synthetic streams and choose the monitored features.
data(st_drift_examples)
features <- c("serie1", "serie2")

# Load the stream with a mean shift.
data <- st_drift_examples$mv_vct_real_drift

# Plot the features monitored by AEDD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# The autoencoder expects values in [0, 1], so rescale the features.
# For simplicity the scale is learned on the whole stream; in production, learn
# it on a reference period and apply it to the incoming data.
monitored <- data[, features]
monitored <- transform(fit(minmax(), monitored), monitored)

# Instantiate the AEDD detector with the simplest autoencoder: a dense encoder-decoder
# (autoenc_ed) that compresses the two features into one latent value. random_state makes
# the training reproducible. Compare reconstruction errors in windows of 100 rows every 10 rows.
model <- dfr_aedd(
  encoding_size = 1,
  ae_class <- autoenc_ed,
    window_size=100,
  monitoring_step = 10
)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), monitored)
detection <- sim$events

# Print the positions where AEDD detected drift.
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

# Plot the features monitored by AEDD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}

# The autoencoder expects values in [0, 1], so rescale the features.
# For simplicity the scale is learned on the whole stream; in production, learn
# it on a reference period and apply it to the incoming data.
monitored <- data[, features]
monitored <- transform(fit(minmax(), monitored), monitored)

# Instantiate the AEDD detector with the simplest autoencoder: a dense encoder-decoder
# (autoenc_ed) that compresses the two features into one latent value. random_state makes
# the training reproducible. Compare reconstruction errors in windows of 100 rows every 10 rows.
model <- dfr_aedd(
  encoding_size = 1,
  ae_class <- autoenc_ed,
    window_size=100,
  monitoring_step = 10
)

# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), monitored)
detection <- sim$events

# Print the positions where AEDD detected drift.
detection[detection$type == "drift", ]

# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}
