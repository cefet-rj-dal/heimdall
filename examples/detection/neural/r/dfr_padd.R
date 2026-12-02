# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# 12 chunks of 200 observations; features 1..3 shift by +1 from chunk 7 onward.
x <- matrix(stats::rnorm(2400 * 10), ncol = 10)
x[1201:2400, 1:3] <- x[1201:2400, 1:3] + 1
stream <- as.data.frame(x)

# Fit PADD on the multivariate stream.
detector <- dfr_padd(
  chunk_size = 200,
  outputs = 12,
  replications = 12,
  sample_size = 50,
  alpha = 0.07,
  threshold = 0.19,
  seed = 1
)
model <- fit(detector, stream)

# Inspect evaluated chunks and detected drifts.
out <- model$drifter_output
evaluated <- which(!is.na(out$significant))
print(data.frame(idx = evaluated, significant = out$significant[evaluated]))
drifts <- which(!is.na(out$significant) & out$significant > 0.19)
print(drifts)

# Plot proportion of significant activations per chunk.
plot(evaluated / 200, out$significant[evaluated], type = "b",
     xlab = "Chunk index", ylab = "Significant fraction",
     main = "dfr_padd activation test ratio")
abline(h = 0.19, col = "blue", lty = 2)
for (idx in drifts) {
  abline(v = idx / 200, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
