# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Feature 'a' shifts mean by +1 after row 600; feature 'b' stays stationary.
data <- data.frame(
  a = c(stats::rnorm(600), stats::rnorm(600, mean = 1)),
  b = stats::rnorm(1200)
)

# Run IKS on the two-feature stream.
detector <- fit(dfr_iks(window_size = 100, seed = 1), data)
drifts <- which(detector$drifter_output$drift)
print(drifts)

# Plot feature 'a' and overlay the detected drifts.
plot(seq_len(nrow(data)), data$a, pch = ".",
     xlab = "Observation", ylab = "a", main = "dfr_iks detections")
abline(v = 600, col = "blue", lty = 2)
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
