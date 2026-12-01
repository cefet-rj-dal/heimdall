# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Generate labelled training sequences (half with a change point, half stationary).
make_sequences <- function(n) {
  change <- sample(5:24, n, replace = TRUE)
  change[seq_len(n / 2)] <- 25
  x <- t(vapply(change, function(c) stats::rnorm(24, ifelse(seq_len(24) < c, 0, 3)), numeric(24)))
  list(x = x, labels = t(vapply(change, function(c) (seq_len(24) >= c) * 1, numeric(24))))
}
train <- make_sequences(96)

# Fit and calibrate a 3-member BCE ensemble.
ensemble <- cpd_ensemble_fit(
  train$x, train$labels,
  model = "bce", n_models = 3, epochs = 10, learning_rate = 0.01, seed = 1
)
ensemble <- cpd_calibrate(ensemble, train$x, train$labels)

# Monitor a stream whose mean shifts from 0 to 3 at observation 16.
stream <- data.frame(value = c(stats::rnorm(15), stats::rnorm(15, mean = 3)))
detector <- fit(dfr_wwaggr(ensemble, window_size = 2), stream)
out <- detector$drifter_output
drifts <- which(out$drift == 1)
print(drifts)

# Plot the aggregated WWAggr score across the stream.
plot(seq_len(nrow(out)), out$score, type = "b",
     xlab = "Observation", ylab = "WWAggr score", main = "dfr_wwaggr detections")
abline(h = 0.5, col = "blue", lty = 2)
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
