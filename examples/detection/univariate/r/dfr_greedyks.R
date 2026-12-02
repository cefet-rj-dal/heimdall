# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Univariate stream whose mean shifts from 1.0 to 1.5 at observation 1001.
x <- c(stats::rnorm(1000, mean = 1, sd = 1), stats::rnorm(1500, mean = 1.5, sd = 1))

# Fit GreedyKS estimating a normal reference distribution from the first 300 points.
detector <- fit(dfr_greedyks(cdf = "norm", reference_size = 300, alpha = 0.01), x)
drifts <- which(detector$drifter_output$drift)
print(drifts)

# Plot the stream and mark the detected drifts.
plot(seq_along(x), x, pch = ".", xlab = "Observation", ylab = "Value",
     main = "dfr_greedyks detections")
abline(v = 1000, col = "blue", lty = 2)
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
