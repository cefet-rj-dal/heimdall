# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Build a 20-dimensional baseline and a stream where half the coordinates flip sign after row 20.
baseline <- matrix(stats::rnorm(2000, mean = 2), ncol = 20)
normal_part <- matrix(stats::rnorm(400, mean = 2), ncol = 20)
flipped_part <- matrix(stats::rnorm(400, mean = 2), ncol = 20) %*% diag(rep(c(1, -1), each = 10))
stream <- as.data.frame(rbind(normal_part, flipped_part))

# Instantiate the cosine similarity drift detector and run it on the stream.
detector <- dfr_cosine(reference = baseline, window_size = 10, threshold = 0.5)
model <- fit(detector, stream)

# Inspect the evaluated windows and locate the drift alarms.
out <- model$drifter_output
print(out[!is.na(out$window_score), ])
drifts <- which(!is.na(out$window_score) & out$window_score < 0.5)
print(drifts)

# Plot the per-observation cosine similarity and mark the detected drifts.
plot(seq_len(nrow(out)), out$score, type = "l",
     xlab = "Observation", ylab = "Cosine similarity",
     main = "dfr_cosine similarity score")
abline(h = 0.5, col = "blue", lty = 2)
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
