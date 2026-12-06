---
title: "dfr_qts Example"
output:
  html_document:
    self_contained: true
---


# Quadtree Spatial Mapping (QTS) Example

`dfr_qts()` maps recent observations onto a quadtree over `[lower, upper]` and signals **virtual concept drift** when the tree occupancy (number of occupied leaves) shifts or its derivative changes significantly relative to a reference period.

**Reference:** Ramos, G., et al. (2024). *Quadtree Spatial Mapping for Unsupervised Concept Drift Detection*. European Symposium on Artificial Neural Networks (ESANN).

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. QTS is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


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
# Plot the features monitored by QTS.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_qts/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_qts/unnamed-chunk-5-2.png)


``` r
# QTS maps observations onto the unit square [0, 1]^2, so rescale the features.
# For simplicity the scale is learned on the whole stream; in production, learn
# it on a reference period and apply it to the incoming data.
monitored <- data[, features]
monitored <- transform(fit(minmax(), monitored), monitored)
```


``` r
# Instantiate the QTS detector.
# Use the first 200 rows as reference and windows of 50 rows.
model <- dfr_qts(window_size = 50, reference_size = 200, height = 3, recent = 0.2)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), monitored)
detection <- sim$events
```


``` r
# Print the positions where QTS detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 255 255  TRUE drift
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

![plot of chunk unnamed-chunk-10](fig/dfr_qts/unnamed-chunk-10-1.png)

![plot of chunk unnamed-chunk-10](fig/dfr_qts/unnamed-chunk-10-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by QTS.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-12](fig/dfr_qts/unnamed-chunk-12-1.png)

![plot of chunk unnamed-chunk-12](fig/dfr_qts/unnamed-chunk-12-2.png)


``` r
# QTS maps observations onto the unit square [0, 1]^2, so rescale the features.
# For simplicity the scale is learned on the whole stream; in production, learn
# it on a reference period and apply it to the incoming data.
monitored <- data[, features]
monitored <- transform(fit(minmax(), monitored), monitored)
```


``` r
# Instantiate the QTS detector.
# Use the first 200 rows as reference and windows of 50 rows.
model <- dfr_qts(window_size = 50, reference_size = 200, height = 3, recent = 0.2)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), monitored)
detection <- sim$events
```


``` r
# Print the positions where QTS detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 257 257  TRUE drift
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

![plot of chunk unnamed-chunk-17](fig/dfr_qts/unnamed-chunk-17-1.png)

![plot of chunk unnamed-chunk-17](fig/dfr_qts/unnamed-chunk-17-2.png)

