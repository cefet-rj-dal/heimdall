---
title: "dfr_psi Example"
output:
  html_document:
    self_contained: true
---


# Population Stability Index (PSI) Example

`dfr_psi()` computes the Population Stability Index per feature over quantile bins of a baseline reference window and flags **virtual concept drift** when any feature's PSI exceeds `threshold` (commonly `0.1` for moderate drift and `0.25` for major drift).

**Reference:** Kurian, F., and Allali, J. (2024). *Population Stability Index for monitoring model inputs*. Journal of Data, Information and Management.

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. PSI is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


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
# Plot the features monitored by PSI.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_psi/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_psi/unnamed-chunk-5-2.png)


``` r
# Instantiate the PSI detector.
# Use the first 200 rows as reference and windows of 50 rows.
model <- dfr_psi(n_reference = 200, window_size = 50, threshold = 0.5)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where PSI detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 300 300  TRUE drift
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

![plot of chunk unnamed-chunk-9](fig/dfr_psi/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_psi/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by PSI.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_psi/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_psi/unnamed-chunk-11-2.png)


``` r
# Instantiate the PSI detector.
# Use the first 200 rows as reference and windows of 50 rows.
model <- dfr_psi(n_reference = 200, window_size = 50, threshold = 0.5)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where PSI detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 300 300  TRUE drift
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

![plot of chunk unnamed-chunk-15](fig/dfr_psi/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_psi/unnamed-chunk-15-2.png)

