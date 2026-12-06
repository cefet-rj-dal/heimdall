---
title: "dfr_llr2 Example"
output:
  html_document:
    self_contained: true
---


# LLR2 (Bayesian Network Log-Likelihood Ratio) Example

`dfr_llr2()` fits a semiparametric Bayesian network (`spbn()`) on an initial baseline and applies a chi-square test to the per-node log-likelihood ratio between a sliding window and a reference window. It detects **virtual concept drift** in multivariate streams, including changes in feature dependencies.

**Reference:** Sojo, L., Bielza, C., and Larrañaga, P. (2027). *LLR2: Unsupervised concept drift detection with semiparametric Bayesian networks*. Expert Systems with Applications.

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. LLR2 is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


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

## Mean shift (`mv_vct_real_drift`)

Both features shift their mean by +15 at observation 250.


``` r
# Load the stream with a mean shift.
data <- st_drift_examples$mv_vct_real_drift
```


``` r
# Plot the features monitored by LLR2.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_llr2/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_llr2/unnamed-chunk-5-2.png)


``` r
# Instantiate the LLR2 detector.
# Fit the Bayesian network on the first 200 rows; test windows of 25 rows every 10 rows.
model <- dfr_llr2(n_baseline = 200, window_size = 25, step = 10)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where LLR2 detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 260 260  TRUE drift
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

![plot of chunk unnamed-chunk-9](fig/dfr_llr2/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_llr2/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by LLR2.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_llr2/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_llr2/unnamed-chunk-11-2.png)


``` r
# Instantiate the LLR2 detector.
# Fit the Bayesian network on the first 200 rows; test windows of 25 rows every 10 rows.
model <- dfr_llr2(n_baseline = 200, window_size = 25, step = 10)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where LLR2 detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 270 270  TRUE drift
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

![plot of chunk unnamed-chunk-15](fig/dfr_llr2/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_llr2/unnamed-chunk-15-2.png)

