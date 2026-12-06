---
title: "dfr_cusum Example"
output:
  html_document:
    self_contained: true
---


# CUSUM Example

CUSUM is a sequential detector that accumulates evidence of persistent deviation. In model monitoring, it is naturally applied to a binary error stream, making it a practical detector for **real concept drift**.

**Reference:** Muthukrishnan, S., Berg, E., and Wu, Y. (2007). *Sequential change detection on data streams*. IEEE ICDMW. <doi:10.1109/ICDMW.2007.89>

## Learning goal

This example shows how to feed a stream of prediction errors into a detector that focuses on performance changes.


``` r
# Load Heimdall and the synthetic benchmark stream.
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
# Plot the binary monitored stream used by CUSUM.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")
```

![plot of chunk unnamed-chunk-4](fig/dfr_cusum/unnamed-chunk-4-1.png)


``` r
# Instantiate the CUSUM detector. A lower threshold (lambda = 10) reacts sooner
# to the persistent increase in errors.
model <- dfr_cusum(lambda = 10)
```


``` r
# Update the detector sequentially over the binary stream.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events
```


``` r
# Print the drift alarms produced by the detector.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 260 260  TRUE drift
```


``` r
# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_cusum/unnamed-chunk-8-1.png)

