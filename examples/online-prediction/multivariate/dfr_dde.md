---
title: "dfr_dde Online Prediction Example"
output:
  html_document:
    self_contained: true
---


# Domino Drift Effect (DDE) Online Prediction Example

`dfr_dde()` monitors a subset of features and estimates drift probabilities on correlated unmonitored features. In this online prediction workflow, `dfr_dde()` is plugged into `adp_retrain()` to monitor **virtual concept drift (multivariate)** and retrain the classifier whenever a drift is reported.

**Reference:** Szűcs, G., and Németh, M. (2025). *Domino drift effect approach for probability estimation of feature drift in high-dimensional data*. KAIS, 67, 4597-4621. <doi:10.1007/s10115-025-02362-0>

## Learning goal

This example is a compact template for online prediction with multivariate distribution-based drift monitoring with Heimdall. DDE is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`). The detector monitors both features jointly.


``` r
# Load daltoolbox, Heimdall and the built-in synthetic data streams.
library(daltoolbox)
library(heimdall)
```


``` r
# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)
```


``` r
# Load the synthetic streams and define the features, the target and the simulation parameters.
data(st_drift_examples)
features <- c("serie1", "serie2")
target <- "target"

# Model threshold
th <- 0.5

# Simulation parameters
batch_size <- 50
warmup_size <- batch_size * 2
```

## Mean shift (`mv_vct_real_drift`)

Both features shift their mean by +15 at observation 250.


``` r
# Load the stream with a mean shift and force the target as a factor.
df <- st_drift_examples$mv_vct_real_drift
df[[target]] <- factor(df[[target]])
slevels <- levels(df[[target]])
```


``` r
# Plot the features, coloured by the target.
for (feature in features) {
  plot(seq_len(nrow(df)), df[[feature]], pch = 20, col = ifelse(df[[target]] == "TRUE", "red", "black"),
       xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_dde/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_dde/unnamed-chunk-5-2.png)


``` r
# Instantiate the DDE detector.
# Monitor serie1 and estimate the drift probability of the correlated serie2.
drifter <- dfr_dde(monitored = c("serie1"), test = "ks", threshold = 0.05, window_size = 100, monitoring_step = 25)

# Define the adp_retrain model
model <- adp_retrain(
  model = cla_knn(target, slevels, k = 1),  # 1-nearest-neighbour classifier (same predictions in R and Python)
  drift_method = drifter,  # Using the DDE detector
  norm_class = nrm_memory(norm_class = minmax()),  # Normalization with minmax
  warmup_size = warmup_size,  # Warmup size used to train models
  incremental_memory = FALSE,  # Do not force retrain in each batch
  class_balance = "inactive",  # No class balancing
  target_uni_drifter = FALSE,  # Uses each features individually
  active_warmup = FALSE,  # Only trains when warmup_size rows are available
  verbose = TRUE  # Shows status messages
)
```


``` r
# Simulation
sim <- fit(stream_prediction(model, features = features, target = target, batch_size = batch_size, th = th), df)
```

```
## adp_retrain detected a drift, discarding old data
```

``` r
results <- sim$results[, setdiff(names(sim$results), "elapsed")]
```


``` r
# Print the results of each batch and the batches where a drift was reported.
results
```

```
##    batch tp fp tn fn drifted accuracy precision    recall        f1
## 1      1  0  0  0  0   FALSE      NaN        NA        NA        NA
## 2      2  0  0  0  0   FALSE      NaN        NA        NA        NA
## 3      3 25  3 19  3   FALSE     0.88 0.8928571 0.8928571 0.8928571
## 4      4 25  2 21  2   FALSE     0.92 0.9259259 0.9259259 0.9259259
## 5      5 21  3 26  0   FALSE     0.94 0.8750000 1.0000000 0.9333333
## 6      6 25 25  0  0   FALSE     0.50 0.5000000 1.0000000 0.6666667
## 7      7 15 35  0  0    TRUE     0.30 0.3000000 1.0000000 0.4615385
## 8      8  0  0  0  0   FALSE      NaN        NA        NA        NA
## 9      9 25  3 20  2   FALSE     0.90 0.8928571 0.9259259 0.9090909
## 10    10 19  5 22  4   FALSE     0.82 0.7916667 0.8260870 0.8085106
```


``` r
# Calculate metrics
print(paste("Precision", sim$summary$precision, "Recall", sim$summary$recall, "F1", sim$summary$f1,
            "Accuracy", sim$summary$accuracy))
```

```
## [1] "Precision 0.670995670995671 Recall 0.933734939759036 F1 0.780856423173803 Accuracy 0.751428571428571"
```


``` r
# Show the detected drifts over each feature.
for (feature in features) {
  plot(seq_len(nrow(df)), df[[feature]], pch = 20, col = ifelse(df[[target]] == "TRUE", "red", "black"),
       xlab = "", ylab = feature)
  abline(v = 250, col = "blue", lty = 2)
  for (drift_index in sim$drifts) {
    abline(v = drift_index * batch_size, col = "red", lty = 3)
  }
}
```

![plot of chunk unnamed-chunk-10](fig/dfr_dde/unnamed-chunk-10-1.png)

![plot of chunk unnamed-chunk-10](fig/dfr_dde/unnamed-chunk-10-2.png)


``` r
# Count the missing predictions: rows of each batch that the model could not classify
# because it was not trained yet (initial warmup, or waiting for new data after a drift).
missing <- batch_size - rowSums(results[, c("tp", "fp", "tn", "fn")])
total <- nrow(results) * batch_size
print(sprintf("Missing predictions: %d of %d (%.0f%%)", sum(missing), total, 100 * sum(missing) / total))
```

```
## [1] "Missing predictions: 150 of 500 (30%)"
```


``` r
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
```

![plot of chunk unnamed-chunk-12](fig/dfr_dde/unnamed-chunk-12-1.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift and force the target as a factor.
df <- st_drift_examples$mv_vdp_real_drift
df[[target]] <- factor(df[[target]])
slevels <- levels(df[[target]])
```


``` r
# Plot the features, coloured by the target.
for (feature in features) {
  plot(seq_len(nrow(df)), df[[feature]], pch = 20, col = ifelse(df[[target]] == "TRUE", "red", "black"),
       xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-14](fig/dfr_dde/unnamed-chunk-14-1.png)

![plot of chunk unnamed-chunk-14](fig/dfr_dde/unnamed-chunk-14-2.png)


``` r
# Instantiate the DDE detector.
# Monitor serie1 and estimate the drift probability of the correlated serie2.
drifter <- dfr_dde(monitored = c("serie1"), test = "ks", threshold = 0.05, window_size = 100, monitoring_step = 25)

# Define the adp_retrain model
model <- adp_retrain(
  model = cla_knn(target, slevels, k = 1),  # 1-nearest-neighbour classifier (same predictions in R and Python)
  drift_method = drifter,  # Using the DDE detector
  norm_class = nrm_memory(norm_class = minmax()),  # Normalization with minmax
  warmup_size = warmup_size,  # Warmup size used to train models
  incremental_memory = FALSE,  # Do not force retrain in each batch
  class_balance = "inactive",  # No class balancing
  target_uni_drifter = FALSE,  # Uses each features individually
  active_warmup = FALSE,  # Only trains when warmup_size rows are available
  verbose = TRUE  # Shows status messages
)
```


``` r
# Simulation
sim <- fit(stream_prediction(model, features = features, target = target, batch_size = batch_size, th = th), df)
```

```
## adp_retrain detected a drift, discarding old data
```

``` r
results <- sim$results[, setdiff(names(sim$results), "elapsed")]
```


``` r
# Print the results of each batch and the batches where a drift was reported.
results
```

```
##    batch tp fp tn fn drifted accuracy precision    recall        f1
## 1      1  0  0  0  0   FALSE      NaN        NA        NA        NA
## 2      2  0  0  0  0   FALSE      NaN        NA        NA        NA
## 3      3 25  3 19  3   FALSE     0.88 0.8928571 0.8928571 0.8928571
## 4      4 25  2 21  2   FALSE     0.92 0.9259259 0.9259259 0.9259259
## 5      5 21  3 26  0   FALSE     0.94 0.8750000 1.0000000 0.9333333
## 6      6 12 11 14 13   FALSE     0.52 0.5217391 0.4800000 0.5000000
## 7      7 10 20 15  5    TRUE     0.50 0.3333333 0.6666667 0.4444444
## 8      8  0  0  0  0   FALSE      NaN        NA        NA        NA
## 9      9 11 17  6 16   FALSE     0.34 0.3928571 0.4074074 0.4000000
## 10    10 12 11 16 11   FALSE     0.56 0.5217391 0.5217391 0.5217391
```


``` r
# Calculate metrics
print(paste("Precision", sim$summary$precision, "Recall", sim$summary$recall, "F1", sim$summary$f1,
            "Accuracy", sim$summary$accuracy))
```

```
## [1] "Precision 0.633879781420765 Recall 0.698795180722892 F1 0.664756446991404 Accuracy 0.665714285714286"
```


``` r
# Show the detected drifts over each feature.
for (feature in features) {
  plot(seq_len(nrow(df)), df[[feature]], pch = 20, col = ifelse(df[[target]] == "TRUE", "red", "black"),
       xlab = "", ylab = feature)
  abline(v = 250, col = "blue", lty = 2)
  for (drift_index in sim$drifts) {
    abline(v = drift_index * batch_size, col = "red", lty = 3)
  }
}
```

![plot of chunk unnamed-chunk-19](fig/dfr_dde/unnamed-chunk-19-1.png)

![plot of chunk unnamed-chunk-19](fig/dfr_dde/unnamed-chunk-19-2.png)


``` r
# Count the missing predictions: rows of each batch that the model could not classify
# because it was not trained yet (initial warmup, or waiting for new data after a drift).
missing <- batch_size - rowSums(results[, c("tp", "fp", "tn", "fn")])
total <- nrow(results) * batch_size
print(sprintf("Missing predictions: %d of %d (%.0f%%)", sum(missing), total, 100 * sum(missing) / total))
```

```
## [1] "Missing predictions: 150 of 500 (30%)"
```


``` r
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
```

![plot of chunk unnamed-chunk-21](fig/dfr_dde/unnamed-chunk-21-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:50:03.875237"
```

