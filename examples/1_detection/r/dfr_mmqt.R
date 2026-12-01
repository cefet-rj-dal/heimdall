# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Batches of 64 points alternating between two modes; mode 1 shifts after batch 50.
make_batch <- function(center) {
  data.frame(x = stats::rnorm(64, center), y = stats::rnorm(64, center))
}
centers <- c(rep(c(0, 4), 25), rep(c(1.5, 4), 10))
stream <- do.call(rbind, lapply(centers, make_batch))

# Fit MMQT on the multimodal batch stream.
detector <- dfr_mmqt(nu = 64, n_train_batches = 40, bins = 8, n_repeats = 2, n_sim = 1000, seed = 1)
model <- fit(detector, stream)
print(model$model$n_modalities)

# Identify batches whose statistic exceeded the threshold.
out <- model$drifter_output
evaluated <- which(!is.na(out$statistic))
drifts <- which(out$statistic > out$threshold)
print(drifts %/% 64)

# Plot batch test statistics and threshold.
plot(evaluated / 64, out$statistic[evaluated], type = "b",
     ylim = range(c(out$statistic[evaluated], out$threshold[evaluated]), na.rm = TRUE),
     xlab = "Batch index", ylab = "MMQT statistic", main = "dfr_mmqt batch statistics")
lines(evaluated / 64, out$threshold[evaluated], col = "blue", lty = 2)
for (idx in drifts) {
  abline(v = idx / 64, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
