---
title: "dfr_eikmeans Example"
output:
  html_document:
    self_contained: true
---


# EI-kMeans Example

`dfr_eikmeans()` partitions the feature space using equal-intensity k-means clusters learned on an initial training window and tests each subsequent window against the reference histogram with Pearson's chi-square test. It detects **virtual concept drift** in multivariate streams.

**Reference:** Liu, A., Lu, J., and Zhang, G. (2021). *Concept drift detection via equal intensity k-means space partitioning*. IEEE Transactions on Cybernetics, 51(6), 3198-3211. <doi:10.1109/TCYB.2020.2983962>

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. EI-kMeans is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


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
# Plot the features monitored by EI-kMeans.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_eikmeans/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_eikmeans/unnamed-chunk-5-2.png)


``` r
# Instantiate the EI-kMeans detector.
# Learn 4 equal-intensity clusters on the first 200 rows; test windows of 25 rows.
model <- dfr_eikmeans(n_train = 200, window_size = 25, k = 4, min_points = 5)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where EI-kMeans detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 275 275  TRUE drift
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

![plot of chunk unnamed-chunk-9](fig/dfr_eikmeans/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_eikmeans/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by EI-kMeans.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_eikmeans/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_eikmeans/unnamed-chunk-11-2.png)


``` r
# Instantiate the EI-kMeans detector.
# Learn 4 equal-intensity clusters on the first 200 rows; test windows of 25 rows.
model <- dfr_eikmeans(n_train = 200, window_size = 25, k = 4, min_points = 5)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where EI-kMeans detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 275 275  TRUE drift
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

![plot of chunk unnamed-chunk-15](fig/dfr_eikmeans/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_eikmeans/unnamed-chunk-15-2.png)

