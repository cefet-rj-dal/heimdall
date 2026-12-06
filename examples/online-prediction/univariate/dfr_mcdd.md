---
title: "dfr_mcdd Online Prediction Example"
output:
  html_document:
    self_contained: true
---


# Mean Comparison Drift Detection (MCDD) Online Prediction Example

`dfr_mcdd()` compares the central tendency of a historical and a recent window of the monitored feature (`serie1`) with statistical tests on their location. In this online prediction workflow, `dfr_mcdd()` is plugged into `adp_retrain()` to monitor **virtual concept drift (univariate)** and retrain the classifier whenever a drift is reported.

**Reference:** Giusti, L., Carvalho, L., Gomes, A. T., Coutinho, R., Soares, J., and Ogasawara, E. (2021). *Analysing flight delay under concept drift*. Evolving Systems. <doi:10.1007/s12530-021-09415-z>

## Learning goal

This example is a compact template for online prediction with univariate distribution-based drift monitoring with Heimdall. MCDD is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`). The detector monitors the feature `serie1`. With these settings, MCDD detects the mean shift two batches after observation 250 but misses the variance shift, because it reacts to changes of the mean. The variance-shift section shows what happens to the classifier when a drift goes unnoticed.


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

![plot of chunk unnamed-chunk-5](fig/dfr_mcdd/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_mcdd/unnamed-chunk-5-2.png)


``` r
# Instantiate the MCDD detector.
drifter <- dfr_mcdd(target_feat = "serie1")

# Define the adp_retrain model
model <- adp_retrain(
  model = cla_knn(target, slevels, k = 1),  # 1-nearest-neighbour classifier (same predictions in R and Python)
  drift_method = drifter,  # Using the MCDD detector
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
## 7      7 15 35  0  0   FALSE     0.30 0.3000000 1.0000000 0.4615385
## 8      8 27 23  0  0    TRUE     0.54 0.5400000 1.0000000 0.7012987
## 9      9  0  0  0  0   FALSE      NaN        NA        NA        NA
## 10    10 23  3 24  0   FALSE     0.94 0.8846154 1.0000000 0.9387755
```


``` r
# Calculate metrics
print(paste("Precision", sim$summary$precision, "Recall", sim$summary$recall, "F1", sim$summary$f1,
            "Accuracy", sim$summary$accuracy))
```

```
## [1] "Precision 0.631372549019608 Recall 0.969879518072289 F1 0.764845605700713 Accuracy 0.717142857142857"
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

![plot of chunk unnamed-chunk-10](fig/dfr_mcdd/unnamed-chunk-10-1.png)

![plot of chunk unnamed-chunk-10](fig/dfr_mcdd/unnamed-chunk-10-2.png)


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

![plot of chunk unnamed-chunk-12](fig/dfr_mcdd/unnamed-chunk-12-1.png)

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

![plot of chunk unnamed-chunk-14](fig/dfr_mcdd/unnamed-chunk-14-1.png)

![plot of chunk unnamed-chunk-14](fig/dfr_mcdd/unnamed-chunk-14-2.png)


``` r
# Instantiate the MCDD detector.
drifter <- dfr_mcdd(target_feat = "serie1")

# Define the adp_retrain model
model <- adp_retrain(
  model = cla_knn(target, slevels, k = 1),  # 1-nearest-neighbour classifier (same predictions in R and Python)
  drift_method = drifter,  # Using the MCDD detector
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
## 7      7 10 20 15  5   FALSE     0.50 0.3333333 0.6666667 0.4444444
## 8      8 14 12 11 13   FALSE     0.50 0.5384615 0.5185185 0.5283019
## 9      9 17 14  9 10   FALSE     0.52 0.5483871 0.6296296 0.5862069
## 10    10 18  8 19  5   FALSE     0.74 0.6923077 0.7826087 0.7346939
```


``` r
# Calculate metrics
print(paste("Precision", sim$summary$precision, "Recall", sim$summary$recall, "F1", sim$summary$f1,
            "Accuracy", sim$summary$accuracy))
```

```
## [1] "Precision 0.66046511627907 Recall 0.735751295336788 F1 0.696078431372549 Accuracy 0.69"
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

![plot of chunk unnamed-chunk-19](fig/dfr_mcdd/unnamed-chunk-19-1.png)

![plot of chunk unnamed-chunk-19](fig/dfr_mcdd/unnamed-chunk-19-2.png)


``` r
# Count the missing predictions: rows of each batch that the model could not classify
# because it was not trained yet (initial warmup, or waiting for new data after a drift).
missing <- batch_size - rowSums(results[, c("tp", "fp", "tn", "fn")])
total <- nrow(results) * batch_size
print(sprintf("Missing predictions: %d of %d (%.0f%%)", sum(missing), total, 100 * sum(missing) / total))
```

```
## [1] "Missing predictions: 100 of 500 (20%)"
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
```

![plot of chunk unnamed-chunk-21](fig/dfr_mcdd/unnamed-chunk-21-1.png)

``` r
for (drift_index in sim$drifts) {
  abline(v = drift_index * batch_size, col = "red", lty = 3)
}
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:50:36.400487"
```

