# Load Heimdall so the detector and built-in datasets are available.
library(daltoolbox)
library(heimdall)

# Fix the seed to keep the example reproducible.
seed <- 1
set.seed(seed)

# Load the synthetic univariate stream used in the walkthrough.
data(st_drift_examples)
serie <- st_drift_examples$uv_virtual_drift

# Plot the monitored variable before starting the sequential updates.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")

# Instantiate the Page-Hinkley detector, watching for both increases and decreases of the mean.
model <- dfr_page_hinkley(
  target_feat = "serie", min_instances = 10,
  delta = 2.0, threshold = 15, direction = "both"
)

# Run the sequential detection loop and record every drift alarm.
sim <- fit(stream_detection(model), serie$serie)
detection <- sim$events

# Print the drift positions detected by Page-Hinkley.
detection[detection$type == "drift", ]

# Overlay the detected drifts on the original numeric stream.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
