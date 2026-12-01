# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Binary error stream with error rate 0.25 -> 0.75 -> 0.25.
x <- c(stats::rbinom(1000, 1, 0.25), stats::rbinom(1000, 1, 0.75), stats::rbinom(1000, 1, 0.25))

# Run FastLR on the binary stream.
detector <- fit(dfr_fastlr(tau = 6, eps = 0.1), x)
out <- detector$drifter_output
alarm_idx <- which(!is.na(out$change_point))
cp_idx <- out$change_point[alarm_idx]
print(data.frame(alarm = alarm_idx, estimated_change_point = cp_idx))

# Plot a rolling error rate with alarm times (red) and estimated change points (blue).
rolling_err <- stats::filter(x, rep(1 / 50, 50), sides = 1)
plot(seq_along(x), rolling_err, type = "l",
     xlab = "Observation", ylab = "Rolling error rate",
     main = "dfr_fastlr detections")
for (idx in alarm_idx) abline(v = idx, col = "red", lty = 2)
for (idx in cp_idx) abline(v = idx, col = "blue", lty = 3)

print(paste("Successfull run at", Sys.time()))
