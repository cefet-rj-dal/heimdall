---
title: "dfr_ecdd Example"
output:
  html_document:
    self_contained: true
---


# ECDD Example

ECDD adapts an EWMA control chart to concept drift detection by smoothing the online error stream and checking whether it departs from its expected range. Because it monitors performance-related signals, it is aimed at **real concept drift**.

**Reference:** Ross, G. J., Adams, N. M., Tasoulis, D. K., and Hand, D. J. (2012). *Exponentially weighted moving average charts for detecting concept drift*. Pattern Recognition Letters, 33(2), 191-198. <doi:10.1016/j.patrec.2011.08.019>

## Learning goal

This example is useful if you want to learn how a smoother, control-chart-style detector can be used inside the standard Heimdall streaming loop.


``` r
# Load Heimdall and the synthetic example stream.
library(daltoolbox)
library(heimdall)
```


``` r
# Fix the seed for reproducibility.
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
# Plot the binary stream that ECDD will monitor.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")
```

![plot of chunk unnamed-chunk-4](fig/dfr_ecdd/unnamed-chunk-4-1.png)


``` r
# Instantiate the ECDD detector.
model <- dfr_ecdd()
```


``` r
# Update the detector sequentially and store the detected alarms.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events
```


``` r
# Print the drift points signaled by ECDD.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 253 253  TRUE drift
```


``` r
# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_ecdd/unnamed-chunk-8-1.png)

