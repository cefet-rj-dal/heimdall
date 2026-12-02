# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Correlated features (a, b); b shifts by +2 starting at observation 2001.
n <- 2600
a <- stats::rnorm(n)
b <- a + stats::rnorm(n, sd = 0.5)
b[2001:n] <- b[2001:n] + 2
stream <- data.frame(a = a, b = b)

# Fit LLR2 over the stream.
detector <- dfr_llr2(n_baseline = 1000, window_size = 200, step = 50)
model <- fit(detector, stream)
print(model$drifts)

# Plot feature 'b' and overlay the detected drifts.
plot(seq_len(nrow(stream)), stream$b, pch = ".",
     xlab = "Observation", ylab = "b", main = "dfr_llr2 detections")
abline(v = 2000, col = "blue", lty = 2)
for (idx in model$drifts) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
