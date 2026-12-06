---
title: "dfr_dde Example"
output:
  html_document:
    self_contained: true
---


# Domino Drift Effect (DDE) Example

`dfr_dde()` monitors a subset of features in a multivariate stream and uses a correlation-based domino curve to estimate the drift probability of the unmonitored features. Because it monitors input distributions, it targets **virtual concept drift**.

**Reference:** Szűcs, G., and Németh, M. (2025). *Domino drift effect approach for probability estimation of feature drift in high-dimensional data*. Knowledge and Information Systems, 67, 4597-4621. <doi:10.1007/s10115-025-02362-0>

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. DDE is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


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
# Plot the features monitored by DDE.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_dde/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_dde/unnamed-chunk-5-2.png)


``` r
# Instantiate the DDE detector.
# Compare windows of 50 rows with the Kolmogorov-Smirnov test every 10 rows.
model <- dfr_dde(test = "ks", window_size = 50, monitoring_step = 10, seed = 1)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where DDE detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 295 295  TRUE drift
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

![plot of chunk unnamed-chunk-9](fig/dfr_dde/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_dde/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by DDE.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_dde/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_dde/unnamed-chunk-11-2.png)


``` r
# Instantiate the DDE detector.
# Compare windows of 50 rows with the Kolmogorov-Smirnov test every 10 rows.
model <- dfr_dde(test = "ks", window_size = 50, monitoring_step = 10, seed = 1)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where DDE detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 315 315  TRUE drift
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

![plot of chunk unnamed-chunk-15](fig/dfr_dde/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_dde/unnamed-chunk-15-2.png)

