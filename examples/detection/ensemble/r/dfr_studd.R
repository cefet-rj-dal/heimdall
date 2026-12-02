# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Two classes separated by x1 + x2 = 0; after row 1200 points cluster near the boundary.
n <- 2400
x <- matrix(stats::rnorm(n * 2), ncol = 2)
x[1201:n, 2] <- -x[1201:n, 1] + stats::rnorm(1200, 0, 0.2)
y <- ifelse(x[, 1] + x[, 2] > 0, "a", "b")
stream <- data.frame(x1 = x[, 1], x2 = x[, 2], class = y)

# Configure teacher classifier and run STUDD.
teacher <- cla_rf("class", c("a", "b"), ntree = 20)
detector <- dfr_studd(
  teacher,
  detector = dfr_page_hinkley(delta = 0.001, threshold = 20),
  window_size = 400,
  seed = 1
)
model <- fit(detector, stream)
drifts <- which(model$drifter_output$drift == 1)
print(drifts)
print(paste("Labels used:", model$labels_used, "out of", nrow(stream)))

# Plot the rolling student-teacher mimicking error and detected drifts.
err <- model$drifter_output$error
rolling_err <- stats::filter(ifelse(is.na(err), 0, err), rep(1 / 50, 50), sides = 1)
plot(seq_along(rolling_err), rolling_err, type = "l",
     xlab = "Observation", ylab = "Rolling mimicking error",
     main = "dfr_studd mimicking error and alarms")
abline(v = 1200, col = "blue", lty = 2)
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
