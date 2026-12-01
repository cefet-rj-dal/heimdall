# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Two clusters; after 700 rows the right cluster moves.
cluster <- function(n, x) data.frame(x1 = stats::rnorm(n, x), x2 = stats::rnorm(n))
stream <- rbind(cluster(350, 0), cluster(350, 5))[sample(700), ]
drifted <- rbind(cluster(150, 0), cluster(150, 6))[sample(300), ]
full_stream <- rbind(stream, drifted)

# Instantiate and run EI-kMeans over the stream.
detector <- dfr_eikmeans(n_train = 500, window_size = 100, k = 10, min_points = 20)
model <- fit(detector, full_stream)

# Inspect evaluated windows and detected drifts (p_value < 0.05).
out <- model$drifter_output
evaluated <- which(!is.na(out$p_value))
print(data.frame(idx = evaluated, out[evaluated, ]))
drifts <- which(out$p_value < 0.05)
print(drifts)

# Plot chi-square statistic across evaluated windows and mark detected drifts.
plot(evaluated, out$statistic[evaluated], type = "b",
     xlab = "Observation", ylab = "Chi-square statistic",
     main = "dfr_eikmeans window test statistics")
abline(v = 700, col = "blue", lty = 2)
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
