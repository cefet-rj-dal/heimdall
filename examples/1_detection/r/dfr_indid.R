# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Build labelled training sequences (half with a change point, half stationary).
make_sequences <- function(n) {
  change <- sample(2:32, n, replace = TRUE)
  change[seq_len(n / 2)] <- 33
  x <- t(vapply(change, function(c) stats::rnorm(32, ifelse(seq_len(32) < c, 1, 6)), numeric(32)))
  labels <- t(vapply(change, function(c) (seq_len(32) >= c) * 1, numeric(32)))
  list(x = x, labels = labels)
}
train <- make_sequences(160)

# Train the InDiD model and monitor a new stream with a shift at observation 21.
indid_model <- indid(train$x, train$labels, T = 8, learning_rate = 0.02, epochs = 25, seed = 1)
stream <- data.frame(value = c(stats::rnorm(20, mean = 1), stats::rnorm(12, mean = 6)))
detector <- fit(dfr_indid(indid_model, threshold = 0.5), stream)

# Inspect probabilities and first drift alarm.
out <- detector$drifter_output
drifts <- which(out$probability > 0.5)
print(drifts)

# Plot the InDiD change probability curve.
plot(seq_len(nrow(out)), out$probability, type = "b", ylim = c(0, 1),
     xlab = "Observation", ylab = "Change probability", main = "dfr_indid output")
abline(h = 0.5, col = "blue", lty = 2)
if (length(drifts) > 0) abline(v = drifts[1], col = "red", lty = 2)

print(paste("Successfull run at", Sys.time()))
