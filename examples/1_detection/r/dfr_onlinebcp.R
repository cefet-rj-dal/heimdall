# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Univariate stream with a mean shift at observation 101.
data <- data.frame(serie = c(stats::rnorm(100, mean = 0), stats::rnorm(100, mean = 3)))

# Run onlineBcp on the stream.
model <- fit(dfr_onlinebcp(target_feat = "serie", theta = 0.95, threshold = 0.7), data)
print(model$changepoints)

# Plot the stream and mark detected change points.
plot(seq_len(nrow(data)), data$serie, type = "l",
     xlab = "Observation", ylab = "serie", main = "dfr_onlinebcp detections")
abline(v = 100, col = "blue", lty = 2)
for (idx in model$changepoints) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
