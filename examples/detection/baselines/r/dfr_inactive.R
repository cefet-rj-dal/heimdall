# Load Heimdall and the synthetic stream example.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
seed <- 1
set.seed(seed)

# Load the univariate numeric stream used in this example.
data(st_drift_examples)
serie <- st_drift_examples$uv_virtual_drift

# Plot the stream; it has four known change points.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")

# Instantiate the inactive baseline.
model <- dfr_inactive()

# Run the usual streaming loop.
sim <- fit(stream_detection(model), serie$serie)
detection <- sim$events

# The baseline never reports a drift, whatever the stream.
detection[detection$type == "drift", ]
print(sum(detection$event))

# The known change points are still there; the baseline simply ignores them.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
for (drift_index in which(serie$event)) {
  abline(v = drift_index, col = "blue", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
