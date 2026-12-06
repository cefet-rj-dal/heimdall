---
title: "dfr_mcdd Example"
output:
  html_document:
    self_contained: true
---


# MCDD Example

MCDD compares historical and recent windows through statistical tests on their central tendency. It is useful when you want to detect shifts in the average behavior of the monitored signal.

In this example, MCDD is used for **virtual concept drift** detection.

**Reference:** Giusti, L., Carvalho, L., Gomes, A. T., Coutinho, R., Soares, J., and Ogasawara, E. (2021). *Analysing flight delay under concept drift*. Evolving Systems. <doi:10.1007/s12530-021-09415-z>

## Learning goal

This example is meant to help you understand the standard Heimdall workflow for a distribution-based detector:

1.  load a stream;
2.  instantiate the detector;
3.  update it one observation at a time;
4.  store the detected drift points;
5.  visualize the alarms on top of the signal.


``` r
# Load Heimdall so the detector and built-in datasets are available.
library(daltoolbox)
library(heimdall)
```


``` r
# Fix the seed to keep the example reproducible.
seed <- 1
set.seed(seed)
```


``` r
# Load the synthetic univariate stream used in the walkthrough.
data(st_drift_examples)
serie <- st_drift_examples$uv_virtual_drift
```


``` r
# Plot the monitored variable before starting the sequential updates.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
```

![plot of chunk unnamed-chunk-4](fig/dfr_mcdd/unnamed-chunk-4-1.png)


``` r
# Instantiate the mean-comparison detector.
model <- dfr_mcdd(target_feat = "serie", window_size = 80, alpha = 0.01)
```


``` r
# Run the sequential detection loop and record every drift alarm.
sim <- fit(stream_detection(model), serie$serie)
detection <- sim$events
```


``` r
# Print the drift positions detected by MCDD.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 215 215  TRUE drift
## 321 321  TRUE drift
## 401 401  TRUE drift
```


``` r
# Overlay the detected drifts on the original numeric stream.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_mcdd/unnamed-chunk-8-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:49:23.785248"
```

