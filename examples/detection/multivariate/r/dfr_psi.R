# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Scores around 610; after row 3000 half of those above 643 drop by 200.
score <- stats::rnorm(5000, mean = 610, sd = 50)
late <- 3001:5000
drop <- late[score[late] > 643 & stats::runif(2000) < 0.5]
score[drop] <- score[drop] - 200
stream <- data.frame(cbm = score)

# Fit PSI detector over the stream.
detector <- dfr_psi(n_reference = 2000, window_size = 500, threshold = 0.1)
model <- fit(detector, stream)
out <- model$drifter_output
evaluated <- which(!is.na(out$psi_cbm))
print(data.frame(idx = evaluated, psi_cbm = out$psi_cbm[evaluated]))
print(model$drifted)

# Plot PSI across evaluated windows.
plot(evaluated, out$psi_cbm[evaluated], type = "b",
     xlab = "Observation", ylab = "PSI (cbm)", main = "dfr_psi window scores")
abline(h = 0.1, col = "blue", lty = 2)
drifts <- evaluated[out$psi_cbm[evaluated] >= 0.1]
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
