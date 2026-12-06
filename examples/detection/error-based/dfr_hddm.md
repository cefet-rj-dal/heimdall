---
title: "dfr_hddm Example"
output:
  html_document:
    self_contained: true
---


# HDDM Example

HDDM_A uses Hoeffding bounds to test whether the mean of the monitored error stream has increased more than expected under stationarity. In practice, this makes it a detector for **real concept drift**.

**Reference:** Frias-Blanco, I., del Campo-Avila, J., Ramos-Jimenez, G., Morales-Bueno, R., Ortiz-Diaz, A., and Caballero-Mota, Y. (2015). *Online and nonparametric drift detection methods based on Hoeffding's bounds*. IEEE Transactions on Knowledge and Data Engineering, 27(3), 810-823. <doi:10.1109/TKDE.2014.2345382>

## Learning goal

This example demonstrates how to use a statistically grounded error-based detector within the standard Heimdall workflow.


``` r
# Load Heimdall and the synthetic stream example.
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
# Plot the binary stream that HDDM_A will monitor.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")
```

![plot of chunk unnamed-chunk-4](fig/dfr_hddm/unnamed-chunk-4-1.png)


``` r
# Instantiate the HDDM_A detector.
model <- dfr_hddm()
```


``` r
# Process the stream sequentially and record the detector alarms.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events
```


``` r
# Print the detected drift points.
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

![plot of chunk unnamed-chunk-8](fig/dfr_hddm/unnamed-chunk-8-1.png)

