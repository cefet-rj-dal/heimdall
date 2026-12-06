---
title: "dfr_fedd Online Prediction Example"
output:
  html_document:
    self_contained: true
---


# Fuzzy Ensemble Drift Detector (FEDD) Example

`dfr_fedd()` runs several distribution-based detectors in parallel and combines their alarms by voting. With `tolerance > 1`, each alarm gives a triangular fuzzy vote that decays over `tolerance` observations (FEDD), so members that fire at nearby, but not identical, positions can reinforce each other. With `tolerance <= 1`, only simultaneous alarms count (crisp voting, CEDD). The voting rule can be `"majority"`, `"efer"` or `"threshold"`. Because the members are unsupervised distribution-based detectors, the ensemble detects **virtual concept drift**. Wrapped in `adp_retrain()`, each drift discards the old training data and the classifier is retrained on the new concept.

**Reference:** Giusti Tavares, L., Lima, J., Melo, M., Chen, C., Garibaldi, J., Scatena, G. S., Costa, A. H. R., Gomi, E. S., Salles, R., Pacitti, E., Santos, I., Siqueira, I. G., Carvalho, D., Coutinho, R., Porto, F., and Ogasawara, E. (2025). *Fuzzy-based ensemble method for robust concept drift detection in multivariate time series*. International Joint Conference on Neural Networks (IJCNN). <doi:10.1109/IJCNN64981.2025.11228919>

## Learning goal

This example is a compact template for online prediction with ensemble drift monitoring. FEDD is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`). The ensemble combines three members: a Levene-based detector (LBDD) on each feature and the multivariate KLDIST detector. The majority vote filters out the isolated false alarms of a single member.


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

![plot of chunk unnamed-chunk-5](fig/dfr_fedd/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_fedd/unnamed-chunk-5-2.png)


``` r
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
## 6      6 25 25  0  0    TRUE     0.50 0.5000000 1.0000000 0.6666667
## 7      7  0  0  0  0   FALSE      NaN        NA        NA        NA
## 8      8 20  0 23  7   FALSE     0.86 1.0000000 0.7407407 0.8510638
## 9      9 26  2 21  1   FALSE     0.94 0.9285714 0.9629630 0.9454545
## 10    10 20  4 23  3   FALSE     0.86 0.8333333 0.8695652 0.8510638
```


``` r
# Calculate metrics
print(paste("Precision", sim$summary$precision, "Recall", sim$summary$recall, "F1", sim$summary$f1,
            "Accuracy", sim$summary$accuracy))
```

```
## [1] "Precision 0.805970149253731 Recall 0.910112359550562 F1 0.854881266490765 Accuracy 0.842857142857143"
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

![plot of chunk unnamed-chunk-10](fig/dfr_fedd/unnamed-chunk-10-1.png)

![plot of chunk unnamed-chunk-10](fig/dfr_fedd/unnamed-chunk-10-2.png)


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

![plot of chunk unnamed-chunk-12](fig/dfr_fedd/unnamed-chunk-12-1.png)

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

![plot of chunk unnamed-chunk-14](fig/dfr_fedd/unnamed-chunk-14-1.png)

![plot of chunk unnamed-chunk-14](fig/dfr_fedd/unnamed-chunk-14-2.png)


``` r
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
## 6      6 12 11 14 13    TRUE     0.52 0.5217391 0.4800000 0.5000000
## 7      7  0  0  0  0   FALSE      NaN        NA        NA        NA
## 8      8 17  9 14 10   FALSE     0.62 0.6538462 0.6296296 0.6415094
## 9      9 11 13 10 16   FALSE     0.42 0.4583333 0.4074074 0.4313725
## 10    10  9 16 11 14   FALSE     0.40 0.3600000 0.3913043 0.3750000
```


``` r
# Calculate metrics
print(paste("Precision", sim$summary$precision, "Recall", sim$summary$recall, "F1", sim$summary$f1,
            "Accuracy", sim$summary$accuracy))
```

```
## [1] "Precision 0.677966101694915 Recall 0.674157303370786 F1 0.676056338028169 Accuracy 0.671428571428571"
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

![plot of chunk unnamed-chunk-19](fig/dfr_fedd/unnamed-chunk-19-1.png)

![plot of chunk unnamed-chunk-19](fig/dfr_fedd/unnamed-chunk-19-2.png)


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

![plot of chunk unnamed-chunk-21](fig/dfr_fedd/unnamed-chunk-21-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:49:30.878133"
```

