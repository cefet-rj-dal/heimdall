---
title: "dfr_indid Online Prediction Example"
output:
  html_document:
    self_contained: true
---


# InDiD (Instant Disorder Detection) Online Prediction Example

`dfr_indid()` wraps a sequence-to-sequence LSTM model trained with the InDiD (or BCE) loss (`indid()`) to output the probability of a change point at every step of the incoming stream. In this online prediction workflow, `dfr_indid()` is plugged into `adp_retrain()` to monitor **virtual concept drift (multivariate)** and retrain the classifier whenever a drift is reported.

**Reference:** Romanenkova, E., Stepikin, A., Morozov, M., and Zaytsev, A. (2022). *InDiD: Instant disorder detection via a principled neural network*. Proceedings of the 30th ACM International Conference on Multimedia, 3152-3162. <doi:10.1145/3503161.3548182>

## Learning goal

This example is a compact template for online prediction with multivariate drift monitoring with Heimdall. InDiD is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`). The detector monitors both features jointly. With these settings, InDiD detects both shifts right after observation 250. In the variance-shift stream it raises a second alarm at batch 9. The model is trained with R's random generator, so the alarms can differ from the Python port (`dalheimdall`).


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

## Train the change-point model

InDiD learns from labelled example sequences, so it is trained once before the simulation. The training sequences are simulated and **standardized** (mean 0, standard deviation 1): the detector standardizes the normalized features it receives from `adp_retrain()` with the statistics of a reference period (`reference_size`), collected again after every drift so that the new regime becomes the new normal. A share of the sequences contains a generic change (a mean shift or a larger spread) at a random position; the rest are stationary, which keeps the model from raising alarms just because time passes.


``` r
# Simulate standardized training sequences of 32 observations with two features.
# A share p_change of them contains a change at a random position: a mean shift of
# 3 to 6 standard deviations or a 2- to 3-fold larger spread. Labels mark the
# observations after the change.
make_sequences <- function(n, seq_len = 32, p_change = 0.3) {
  x <- array(stats::rnorm(n * seq_len * 2), c(n, seq_len, 2))
  labels <- matrix(0, n, seq_len)
  for (i in which(stats::runif(n) < p_change)) {
    after <- sample(2:seq_len, 1):seq_len
    if (stats::runif(1) < 0.5) {
      x[i, after, ] <- x[i, after, ] + sample(c(-1, 1), 1) * stats::runif(1, 3, 6)
    } else {
      x[i, after, ] <- x[i, after, ] * stats::runif(1, 2, 3)
    }
    labels[i, after] <- 1
  }
  list(x = x, labels = labels)
}

train <- make_sequences(400)
```


``` r
# Train the InDiD model, a small LSTM that outputs the probability of a change at each step.
indid_model <- indid(train$x, train$labels, hidden_size=8, learning_rate = 0.02, epochs = 100, seed = seed)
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

![plot of chunk unnamed-chunk-7](fig/dfr_indid/unnamed-chunk-7-1.png)

![plot of chunk unnamed-chunk-7](fig/dfr_indid/unnamed-chunk-7-2.png)


``` r
# Instantiate the InDiD detector.
# The first 50 rows after each reset form the reference used to standardize the stream,
# and the LSTM state restarts every 32 rows, the length of the training sequences.
drifter <- dfr_indid(indid_model, threshold = 0.8, horizon = 32, reference_size = 50)

# Define the adp_retrain model
model <- adp_retrain(
  model = cla_knn(target, slevels, k = 1),  # 1-nearest-neighbour classifier (same predictions in R and Python)
  drift_method = drifter,  # Using the InDiD detector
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

![plot of chunk unnamed-chunk-12](fig/dfr_indid/unnamed-chunk-12-1.png)

![plot of chunk unnamed-chunk-12](fig/dfr_indid/unnamed-chunk-12-2.png)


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

![plot of chunk unnamed-chunk-14](fig/dfr_indid/unnamed-chunk-14-1.png)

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

![plot of chunk unnamed-chunk-16](fig/dfr_indid/unnamed-chunk-16-1.png)

![plot of chunk unnamed-chunk-16](fig/dfr_indid/unnamed-chunk-16-2.png)


``` r
# Instantiate the InDiD detector.
# The first 50 rows after each reset form the reference used to standardize the stream,
# and the LSTM state restarts every 32 rows, the length of the training sequences.
drifter <- dfr_indid(indid_model, threshold = 0.8, horizon = 32, reference_size = 50)

# Define the adp_retrain model
model <- adp_retrain(
  model = cla_knn(target, slevels, k = 1),  # 1-nearest-neighbour classifier (same predictions in R and Python)
  drift_method = drifter,  # Using the InDiD detector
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
## 9      9 11 13 10 16    TRUE     0.42 0.4583333 0.4074074 0.4313725
## 10    10  0  0  0  0   FALSE      NaN        NA        NA        NA
```


``` r
# Calculate metrics
print(paste("Precision", sim$summary$precision, "Recall", sim$summary$recall, "F1", sim$summary$f1,
            "Accuracy", sim$summary$accuracy))
```

```
## [1] "Precision 0.730263157894737 Recall 0.716129032258065 F1 0.723127035830619 Accuracy 0.716666666666667"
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

![plot of chunk unnamed-chunk-21](fig/dfr_indid/unnamed-chunk-21-1.png)

![plot of chunk unnamed-chunk-21](fig/dfr_indid/unnamed-chunk-21-2.png)


``` r
# Count the missing predictions: rows of each batch that the model could not classify
# because it was not trained yet (initial warmup, or waiting for new data after a drift).
missing <- batch_size - rowSums(results[, c("tp", "fp", "tn", "fn")])
total <- nrow(results) * batch_size
print(sprintf("Missing predictions: %d of %d (%.0f%%)", sum(missing), total, 100 * sum(missing) / total))
```

```
## [1] "Missing predictions: 200 of 500 (40%)"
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

![plot of chunk unnamed-chunk-23](fig/dfr_indid/unnamed-chunk-23-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:52:47.867712"
```

