# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Mixture of two 3D Gaussians whose weight changes after row 1200.
mixture <- function(n, p) {
  wide <- stats::runif(n) > p
  matrix(stats::rnorm(n * 3, 20, ifelse(wide, 50, 10)), n)
}
stream <- as.data.frame(rbind(mixture(1200, 0.2), mixture(800, 0.8)))

# Fit MCD-DD with compact sub-window and encoder parameters.
detector <- dfr_mcd(
  window_size = 400,
  n_sub = 5,
  m = 15,
  k = 6,
  hidden_size = 16,
  output_size = 16,
  epochs = 1,
  seed = 1
)
model <- fit(detector, stream)

# Inspect evaluated windows and detected drifts.
out <- model$drifter_output
evaluated <- which(!is.na(out$mcd))
print(data.frame(idx = evaluated, out[evaluated, ]))
drifts <- which(out$mcd > out$threshold)
print(drifts)

# Plot MCD score vs. threshold on evaluated windows.
plot(evaluated, out$mcd[evaluated], type = "b",
     ylim = range(c(out$mcd[evaluated], out$threshold[evaluated]), na.rm = TRUE),
     xlab = "Observation", ylab = "MCD", main = "dfr_mcd discrepancy vs. threshold")
lines(evaluated, out$threshold[evaluated], col = "blue", lty = 2)
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
