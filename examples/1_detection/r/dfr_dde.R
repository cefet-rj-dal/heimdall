# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Generate six features in two correlated groups; the first group shifts twice.
n <- 400
make_block <- function(n, shift) {
  a <- stats::rnorm(n, shift)
  b <- stats::rnorm(n)
  data.frame(
    a1 = a + stats::rnorm(n, sd = 0.3),
    a2 = a + stats::rnorm(n, sd = 0.3),
    a3 = a + stats::rnorm(n, sd = 0.3),
    b1 = b + stats::rnorm(n, sd = 0.3),
    b2 = b + stats::rnorm(n, sd = 0.3),
    b3 = b + stats::rnorm(n, sd = 0.3)
  )
}
stream <- rbind(make_block(n, 0), make_block(n, 3), make_block(n, 3), make_block(n, 6))

# Monitor only a1 and b1; DDE predicts drift on the unmonitored features.
detector <- dfr_dde(
  monitored = c("a1", "b1"),
  test = "ks",
  threshold = 1e-3,
  window_size = 200,
  monitoring_step = 50
)
model <- fit(detector, stream)

# Inspect the DDE curve, per-feature drift scores, and detected events.
print(model$curve)
print(model$feature_drift)
print(model$detections)

# Plot monitored feature a1 with the confirmed drift detections.
plot(seq_len(nrow(stream)), stream$a1, type = "l",
     xlab = "Observation", ylab = "a1", main = "dfr_dde detections on group A")
for (d in model$detections) {
  abline(v = d$observation, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
