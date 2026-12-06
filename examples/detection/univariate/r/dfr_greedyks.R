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

# Instantiate GreedyKS, estimating a normal reference distribution from the first 30
# observations after each reset.
model <- dfr_greedyks(target_feat = "serie", cdf = "norm", reference_size = 30, alpha = 0.01)

# Run the sequential detection loop and record every drift alarm.
sim <- fit(stream_detection(model), serie$serie)
detection <- sim$events

# Print the drift positions detected by GreedyKS.
detection[detection$type == "drift", ]

# Overlay the detected drifts on the original numeric stream.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
