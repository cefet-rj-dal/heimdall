---
title: "dfr_iks Example"
output:
  html_document:
    self_contained: true
---


# Incremental Kolmogorov-Smirnov (IKS) Example

`dfr_iks()` maintains an incremental two-sample Kolmogorov-Smirnov test per feature on a treap with lazy propagation, comparing a reference sample against a sliding window in `O(log n)` per update. It targets **virtual concept drift**.

**Reference:** dos Reis, D. M., Flach, P., Matwin, S., and Batista, G. (2016). *Fast Unsupervised Online Drift Detection Using Incremental Kolmogorov-Smirnov Test*. Proceedings of the 22nd ACM SIGKDD Conference on Knowledge Discovery and Data Mining, 1545-1554. <doi:10.1145/2939672.2939836>

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. IKS is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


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
# Plot the features monitored by IKS.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_iks/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_iks/unnamed-chunk-5-2.png)


``` r
# Instantiate the IKS detector.
# Compare a reference sample with a sliding window of 100 rows.
model <- dfr_iks(window_size = 100, seed = 1)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where IKS detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 274 274  TRUE drift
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

![plot of chunk unnamed-chunk-9](fig/dfr_iks/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_iks/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by IKS.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_iks/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_iks/unnamed-chunk-11-2.png)


``` r
# Instantiate the IKS detector.
# Compare a reference sample with a sliding window of 100 rows.
model <- dfr_iks(window_size = 100, seed = 1)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where IKS detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 350 350  TRUE drift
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

![plot of chunk unnamed-chunk-15](fig/dfr_iks/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_iks/unnamed-chunk-15-2.png)

