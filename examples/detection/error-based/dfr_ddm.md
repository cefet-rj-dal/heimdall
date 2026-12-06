---
title: "dfr_ddm Example"
output:
  html_document:
    self_contained: true
---


# DDM Example

DDM monitors the online error rate of a predictive process under the assumption that a stable model should keep its error under control over time. Because it operates on model errors, it is a detector of **real concept drift**.

**Reference:** Gama, J., Medas, P., Castillo, G., and Rodrigues, P. P. (2004). *Learning with drift detection*. SBIA. <doi:10.1007/978-3-540-28645-5_29>

## Learning goal

This example is a compact template for error-based drift monitoring with Heimdall.


``` r
# Load Heimdall and the built-in synthetic data stream.
library(daltoolbox)
library(heimdall)
```


``` r
# Fix the seed to make the example reproducible.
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
# Plot the binary stream monitored by DDM.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")
```

![plot of chunk unnamed-chunk-4](fig/dfr_ddm/unnamed-chunk-4-1.png)


``` r
# Instantiate the DDM detector. A longer warm-up (min_instances = 50) avoids
# alarms while the error-rate estimate is still based on few observations.
model <- dfr_ddm(min_instances = 50)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events
```


``` r
# Print the positions where DDM detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 257 257  TRUE drift
```


``` r
# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_ddm/unnamed-chunk-8-1.png)

