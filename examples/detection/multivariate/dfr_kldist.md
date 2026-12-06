---
title: "dfr_kldist Example"
output:
  html_document:
    self_contained: true
---


# KLDIST Example

This detector compares historical and recent windows through the Kullback-Leibler divergence. It is a direct way to monitor whether the observed distribution itself is changing over time.

In this example, KLDIST is used for **virtual concept drift** detection.

**Reference:** Kullback, S., and Leibler, R. A. (1951). *On information and sufficiency*. The Annals of Mathematical Statistics, 22(1), 79-86. <doi:10.1214/aoms/1177729694>

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. KLDIST is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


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
# Plot the features monitored by KLDIST.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_kldist/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_kldist/unnamed-chunk-5-2.png)


``` r
# Instantiate the KLDIST detector.
# Compare windows of 100 rows using histograms with 10 bins.
model <- dfr_kldist(window_size = 100, threshold = 0.1, breaks = 10)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where KLDIST detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 261 261  TRUE drift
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

![plot of chunk unnamed-chunk-9](fig/dfr_kldist/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_kldist/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by KLDIST.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_kldist/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_kldist/unnamed-chunk-11-2.png)


``` r
# Instantiate the KLDIST detector.
# Compare windows of 100 rows using histograms with 10 bins.
model <- dfr_kldist(window_size = 100, threshold = 0.1, breaks = 10)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where KLDIST detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 298 298  TRUE drift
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

![plot of chunk unnamed-chunk-15](fig/dfr_kldist/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_kldist/unnamed-chunk-15-2.png)

