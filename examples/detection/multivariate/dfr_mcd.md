---
title: "dfr_mcd Example"
output:
  html_document:
    self_contained: true
---


# Maximum Concept Discrepancy (MCD-DD) Example

`dfr_mcd()` trains a contrastive set encoder over sample sets drawn from sub-windows and signals **virtual concept drift** when the Maximum Concept Discrepancy (MCD) between consecutive sub-window concepts exceeds a learned quantile threshold.

**Reference:** Wan, K., Liang, Y., and Yoon, S. (2024). *Online drift detection with maximum concept discrepancy*. Proceedings of the 30th ACM SIGKDD Conference on Knowledge Discovery and Data Mining, 2924-2935. <doi:10.1145/3637528.3672016>

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. MCD is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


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
# Plot the features monitored by MCD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_mcd/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_mcd/unnamed-chunk-5-2.png)


``` r
# Instantiate the MCD detector.
# Learn concepts from sub-windows of a 200-row window with a small set encoder.
model <- dfr_mcd(window_size = 200, n_sub = 10, m = 10, k = 6, hidden_size = 16, output_size = 16, seed = 1)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where MCD detected drift.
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

![plot of chunk unnamed-chunk-9](fig/dfr_mcd/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_mcd/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by MCD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_mcd/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_mcd/unnamed-chunk-11-2.png)


``` r
# Instantiate the MCD detector.
# Learn concepts from sub-windows of a 200-row window with a small set encoder.
model <- dfr_mcd(window_size = 200, n_sub = 10, m = 10, k = 6, hidden_size = 16, output_size = 16, seed = 1)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where MCD detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 280 280  TRUE drift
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

![plot of chunk unnamed-chunk-15](fig/dfr_mcd/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_mcd/unnamed-chunk-15-2.png)

