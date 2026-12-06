---
title: "dfr_wwaggr Example"
output:
  html_document:
    self_contained: true
---


# WWAggr (Window Wasserstein Aggregation) Example

`dfr_wwaggr()` aggregates the calibrated change-point scores of an ensemble of deep change-point detectors (`cpd_ensemble_fit()` + `cpd_calibrate()`) using window Wasserstein distance (or MMD / summary statistics) and raises an alarm when the aggregated score exceeds `threshold`. It detects **virtual concept drift**.

**Reference:** Stepikin, A., Romanenkova, E., and Zaytsev, A. (2025). *WWAggr: A window Wasserstein-based aggregation for ensemble change point detection*. 2025 IEEE International Conference on Data Mining (ICDM), 1535-1544. <doi:10.1109/ICDM65498.2025.00163>

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. WWAggr is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


``` r
# Load Heimdall and the built-in synthetic data streams.
library(daltoolbox)
library(heimdall)
```


``` r
# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)
```


``` r
# Load the synthetic streams and choose the monitored features.
data(st_drift_examples)
features <- c("serie1", "serie2")
```

## Train the change-point model

WWAggr learns from labelled example sequences, so it is trained once before monitoring. The training sequences are simulated and **standardized** (mean 0, standard deviation 1): the detector standardizes the stream with the statistics of a reference period (`reference_size`), collected again after every drift so that the new regime becomes the new normal. A share of the sequences contains a generic change (a mean shift or a larger spread) at a random position; the rest are stationary, which keeps the model from raising alarms just because time passes.


``` r
# Simulate standardized training sequences of 32 observations with two features.
# A share p_change of them contains a change at a random position: a mean shift of
# 3 to 6 standard deviations or a 2- to 3-fold larger spread. Labels mark the
# observations after the change.
make_sequences <- function(n, seq_len = 32, p_change = 0.2) {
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
# Train an ensemble of 3 change-point models and calibrate their scores.
ensemble <- cpd_ensemble_fit(train$x, train$labels, model="bce", n_models = 3, epochs = 10, learning_rate = 0.01, seed = seed)
ensemble <- cpd_calibrate(ensemble, train$x, train$labels)
```

## Mean shift (`mv_vct_real_drift`)

Both features shift their mean by +15 at observation 250.


``` r
# Load the stream with a mean shift.
data <- st_drift_examples$mv_vct_real_drift
```


``` r
# Plot the features monitored by WWAggr.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-7](fig/dfr_wwaggr/unnamed-chunk-7-1.png)

![plot of chunk unnamed-chunk-7](fig/dfr_wwaggr/unnamed-chunk-7-2.png)


``` r
# Instantiate the WWAggr detector.
# The first 30 rows after each reset form the reference used to standardize the stream,
# the scores are compared over windows of 2 rows, and the members restart every 32 rows.
model <- dfr_wwaggr(ensemble, window_size = 2, threshold = 0.5, horizon = 32, reference_size = 30)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where WWAggr detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 253 253  TRUE drift
```


``` r
# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_wwaggr/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_wwaggr/unnamed-chunk-11-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by WWAggr.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-13](fig/dfr_wwaggr/unnamed-chunk-13-1.png)

![plot of chunk unnamed-chunk-13](fig/dfr_wwaggr/unnamed-chunk-13-2.png)


``` r
# Instantiate the WWAggr detector.
# The first 30 rows after each reset form the reference used to standardize the stream,
# the scores are compared over windows of 2 rows, and the members restart every 32 rows.
model <- dfr_wwaggr(ensemble, window_size = 2, threshold = 0.5, horizon = 32, reference_size = 30)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where WWAggr detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 291 291  TRUE drift
```


``` r
# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}
```

![plot of chunk unnamed-chunk-17](fig/dfr_wwaggr/unnamed-chunk-17-1.png)

![plot of chunk unnamed-chunk-17](fig/dfr_wwaggr/unnamed-chunk-17-2.png)

