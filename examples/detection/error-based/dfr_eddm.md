---
title: "dfr_eddm Example"
output:
  html_document:
    self_contained: true
---


# EDDM Example

EDDM extends DDM by monitoring the distance between classification errors instead of only the error rate. This makes it especially useful when **real concept drift** is gradual rather than abrupt.

**Reference:** Baena-Garcia, M., del Campo-Avila, J., Fidalgo, R., Bifet, A., Gavaldà, R., and Morales-Bueno, R. (2006). *Early drift detection method*. Fourth International Workshop on Knowledge Discovery from Data Streams.

## Learning goal

This example is a practical template for users who want to monitor gradual degradation in predictive behavior.


``` r
# Load Heimdall and the built-in synthetic stream.
library(daltoolbox)
library(heimdall)
```


``` r
# Fix the seed so the results are reproducible.
seed <- 1
set.seed(seed)
```


``` r
# Load the error stream: 1 = wrong prediction, 0 = correct prediction.
# The error rate rises from about 10% to 50% at row 250 (real drift).
data(st_drift_examples)
data <- st_drift_examples$uv_error_real_drift
```


``` r
# Visualize the binary stream that EDDM will monitor.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")
```

![plot of chunk unnamed-chunk-4](fig/dfr_eddm/unnamed-chunk-4-1.png)


``` r
# Instantiate the EDDM detector. A stricter drift level (out_control_level = 0.8)
# ignores the natural fluctuation of the distance between errors.
model <- dfr_eddm(out_control_level = 0.8)
```


``` r
# Process the stream sequentially and store each detected alarm.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events
```


``` r
# Print the drift alarms returned by EDDM.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 266 266  TRUE drift
```


``` r
# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_eddm/unnamed-chunk-8-1.png)

