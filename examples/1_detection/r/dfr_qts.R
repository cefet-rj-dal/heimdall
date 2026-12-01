# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Concentrated cluster in [0, 1]^2 that spreads uniformly after row 1500.
n <- 1500
before <- data.frame(x = stats::rnorm(n, 0.3, 0.05), y = stats::rnorm(n, 0.3, 0.05))
after <- data.frame(x = stats::runif(n), y = stats::runif(n))
stream <- rbind(before, after)

# Fit QTS over the 2D stream.
model <- fit(dfr_qts(window_size = 200, reference_size = 600), stream)
print(model$detections)

# Plot quadtree occupancy and overlay the detected drifts.
plot(model$drifter_output$occupancy, type = "l",
     xlab = "Observation", ylab = "Occupancy", main = "dfr_qts occupancy curve")
abline(v = n, col = "blue", lty = 2)
if (nrow(model$detections) > 0) {
  abline(v = model$detections$observation, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
