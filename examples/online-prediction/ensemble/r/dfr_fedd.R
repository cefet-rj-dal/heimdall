# Load daltoolbox, Heimdall and the built-in synthetic data streams.
library(daltoolbox)
library(heimdall)

# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)

# Load the synthetic streams and define the features, the target and the simulation parameters.
data(st_drift_examples)
features <- c("serie1", "serie2")
target <- "target"

# Model threshold
th <- 0.5

# Simulation parameters
batch_size <- 50
warmup_size <- batch_size * 2

# Load the stream with a mean shift and force the target as a factor.
df <- st_drift_examples$mv_vct_real_drift
df[[target]] <- factor(df[[target]])
slevels <- levels(df[[target]])

# Plot the features, coloured by the target.
for (feature in features) {
  plot(seq_len(nrow(df)), df[[feature]], pch = 20, col = ifelse(df[[target]] == "TRUE", "red", "black"),
       xlab = "", ylab = feature)
}

# Instantiate the FEDD detector.
# Combine an LBDD on each feature with a multivariate KLDIST. A drift is reported when the
# fuzzy votes of a majority of the members, spread over 30 observations, agree.
drifter <- dfr_fedd(
  list(
    lbdd_serie1 = dfr_lbdd(target_feat = "serie1", window_size = 40, alpha = 0.01),
    lbdd_serie2 = dfr_lbdd(target_feat = "serie2", window_size = 40, alpha = 0.01),
    kldist = dfr_kldist(window_size = 100, threshold = 0.1, breaks = 10)
  ),
  voting = "majority",
  tolerance = 30
)

# Define the adp_retrain model
model <- adp_retrain(
  model = cla_knn(target, slevels, k = 1),  # 1-nearest-neighbour classifier (same predictions in R and Python)
  drift_method = drifter,  # Using FEDD
  norm_class = nrm_memory(norm_class = minmax()),  # Normalization with minmax
  warmup_size = warmup_size,  # Warmup size used to train models
  incremental_memory = FALSE,  # Do not force retrain in each batch
  class_balance = "inactive",  # No class balancing
  target_uni_drifter = FALSE,  # Uses each features individually
  active_warmup = FALSE,  # Only trains when warmup_size rows are available
  verbose = TRUE  # Shows status messages
)

# Simulation
sim <- fit(stream_prediction(model, features = features, target = target, batch_size = batch_size, th = th), df)
results <- sim$results[, setdiff(names(sim$results), "elapsed")]

# Print the results of each batch and the batches where a drift was reported.
results

# Calculate metrics
print(paste("Precision", sim$summary$precision, "Recall", sim$summary$recall, "F1", sim$summary$f1,
            "Accuracy", sim$summary$accuracy))

# Show the detected drifts over each feature.
for (feature in features) {
  plot(seq_len(nrow(df)), df[[feature]], pch = 20, col = ifelse(df[[target]] == "TRUE", "red", "black"),
       xlab = "", ylab = feature)
  abline(v = 250, col = "blue", lty = 2)
  for (drift_index in sim$drifts) {
    abline(v = drift_index * batch_size, col = "red", lty = 3)
  }
}

# Count the missing predictions: rows of each batch that the model could not classify
# because it was not trained yet (initial warmup, or waiting for new data after a drift).
missing <- batch_size - rowSums(results[, c("tp", "fp", "tn", "fn")])
total <- nrow(results) * batch_size
print(sprintf("Missing predictions: %d of %d (%.0f%%)", sum(missing), total, 100 * sum(missing) / total))

# Plot the classification performance over time (accuracy of each batch). Grey areas are
# batches with missing predictions; dotted red lines mark the detected drifts (retraining).
plot(results$batch * batch_size, results$accuracy, type = "b", pch = 19, ylim = c(0, 1.05),
     xlab = "Observation", ylab = "Batch accuracy",
     main = sprintf("Missing predictions: %d of %d (%.0f%%)", sum(missing), total, 100 * sum(missing) / total))
for (b in results$batch[missing > 0]) {
  rect((b - 1) * batch_size, -1, b * batch_size, 2, col = grDevices::adjustcolor("grey", alpha.f = 0.3), border = NA)
}
abline(v = 250, col = "blue", lty = 2)
for (drift_index in sim$drifts) {
  abline(v = drift_index * batch_size, col = "red", lty = 3)
}

# Load the stream with a variance shift and force the target as a factor.
df <- st_drift_examples$mv_vdp_real_drift
df[[target]] <- factor(df[[target]])
slevels <- levels(df[[target]])

# Plot the features, coloured by the target.
for (feature in features) {
  plot(seq_len(nrow(df)), df[[feature]], pch = 20, col = ifelse(df[[target]] == "TRUE", "red", "black"),
       xlab = "", ylab = feature)
}

# Instantiate the FEDD detector.
# Combine an LBDD on each feature with a multivariate KLDIST. A drift is reported when the
# fuzzy votes of a majority of the members, spread over 30 observations, agree.
drifter <- dfr_fedd(
  list(
    lbdd_serie1 = dfr_lbdd(target_feat = "serie1", window_size = 40, alpha = 0.01),
    lbdd_serie2 = dfr_lbdd(target_feat = "serie2", window_size = 40, alpha = 0.01),
    kldist = dfr_kldist(window_size = 100, threshold = 0.1, breaks = 10)
  ),
  voting = "majority",
  tolerance = 30
)

# Define the adp_retrain model
model <- adp_retrain(
  model = cla_knn(target, slevels, k = 1),  # 1-nearest-neighbour classifier (same predictions in R and Python)
  drift_method = drifter,  # Using FEDD
  norm_class = nrm_memory(norm_class = minmax()),  # Normalization with minmax
  warmup_size = warmup_size,  # Warmup size used to train models
  incremental_memory = FALSE,  # Do not force retrain in each batch
  class_balance = "inactive",  # No class balancing
  target_uni_drifter = FALSE,  # Uses each features individually
  active_warmup = FALSE,  # Only trains when warmup_size rows are available
  verbose = TRUE  # Shows status messages
)

# Simulation
sim <- fit(stream_prediction(model, features = features, target = target, batch_size = batch_size, th = th), df)
results <- sim$results[, setdiff(names(sim$results), "elapsed")]

# Print the results of each batch and the batches where a drift was reported.
results

# Calculate metrics
print(paste("Precision", sim$summary$precision, "Recall", sim$summary$recall, "F1", sim$summary$f1,
            "Accuracy", sim$summary$accuracy))

# Show the detected drifts over each feature.
for (feature in features) {
  plot(seq_len(nrow(df)), df[[feature]], pch = 20, col = ifelse(df[[target]] == "TRUE", "red", "black"),
       xlab = "", ylab = feature)
  abline(v = 250, col = "blue", lty = 2)
  for (drift_index in sim$drifts) {
    abline(v = drift_index * batch_size, col = "red", lty = 3)
  }
}

# Count the missing predictions: rows of each batch that the model could not classify
# because it was not trained yet (initial warmup, or waiting for new data after a drift).
missing <- batch_size - rowSums(results[, c("tp", "fp", "tn", "fn")])
total <- nrow(results) * batch_size
print(sprintf("Missing predictions: %d of %d (%.0f%%)", sum(missing), total, 100 * sum(missing) / total))

# Plot the classification performance over time (accuracy of each batch). Grey areas are
# batches with missing predictions; dotted red lines mark the detected drifts (retraining).
plot(results$batch * batch_size, results$accuracy, type = "b", pch = 19, ylim = c(0, 1.05),
     xlab = "Observation", ylab = "Batch accuracy",
     main = sprintf("Missing predictions: %d of %d (%.0f%%)", sum(missing), total, 100 * sum(missing) / total))
for (b in results$batch[missing > 0]) {
  rect((b - 1) * batch_size, -1, b * batch_size, 2, col = grDevices::adjustcolor("grey", alpha.f = 0.3), border = NA)
}
abline(v = 250, col = "blue", lty = 2)
for (drift_index in sim$drifts) {
  abline(v = drift_index * batch_size, col = "red", lty = 3)
}

print(paste("Successfull run at", Sys.time()))
