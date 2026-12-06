---
title: "dfr_padd Example"
output:
  html_document:
    self_contained: true
---


# Parallel Activations Drift Detector (PADD) Example

`dfr_padd()` passes incoming data chunks through a random, untrained neural network and applies repeated t-tests to compare the resulting output activations against those collected since the last drift. It detects **virtual concept drift** in multivariate streams without labels.

**Reference:** Komorniczak, J., and Ksieniewicz, P. (2024). *PADD: Parallel Activations Drift Detector*. arXiv:2404.07776.

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. PADD is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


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
# Plot the features monitored by PADD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_padd/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_padd/unnamed-chunk-5-2.png)


``` r
# Instantiate the PADD detector.
# Pass chunks of 50 rows through a random network and compare the activations.
model <- dfr_padd(chunk_size = 50, sample_size = 50, threshold = 0.5, seed = 1)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where PADD detected drift.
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

![plot of chunk unnamed-chunk-9](fig/dfr_padd/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_padd/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by PADD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_padd/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_padd/unnamed-chunk-11-2.png)


``` r
# Instantiate the PADD detector.
# Pass chunks of 50 rows through a random network and compare the activations.
model <- dfr_padd(chunk_size = 50, sample_size = 50, threshold = 0.5, seed = 1)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where PADD detected drift.
detection[detection$type == "drift", ]
```

```
## [1] idx   event type 
## <0 rows> (or 0-length row.names)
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

![plot of chunk unnamed-chunk-15](fig/dfr_padd/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_padd/unnamed-chunk-15-2.png)

