# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)

# Two in-distribution classes followed by 20 covariate-shifted inputs with high confidence.
make_rows <- function(n, center, p1) {
  e <- sweep(matrix(stats::rnorm(3 * n, sd = 0.05), n), 2, center, "+")
  data.frame(e1 = e[, 1], e2 = e[, 2], e3 = e[, 3], p1 = p1, p2 = 1 - p1)
}

stream <- rbind(
  make_rows(50, c(1, 0, 0), 0.9),
  make_rows(50, c(0, 1, 0), 0.1),
  make_rows(20, c(0, 0, 1), 0.9)
)

# Instantiate and fit PROTON over the embedding + probability stream.
detector <- dfr_proton(
  embedding_cols = c("e1", "e2", "e3"),
  prob_cols = c("p1", "p2")
)
model <- fit(detector, stream)
out <- model$drifter_output
tail(out[, c("score", "base_score", "proto_score", "alpha")], 10)

# Plot the fused PROTON OOD score; notice the jump after observation 100.
plot(
  seq_len(nrow(out)),
  out$score,
  type = "l",
  xlab = "Observation",
  ylab = "PROTON OOD score",
  main = "dfr_proton fused OOD score"
)
abline(v = 100, col = "red", lty = 2)

print(paste("Successfull run at", Sys.time()))
