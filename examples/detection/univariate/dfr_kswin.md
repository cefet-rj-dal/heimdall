---
title: "dfr_kswin Example"
output:
  html_document:
    self_contained: true
---


# KSWIN Example

KSWIN applies a Kolmogorov-Smirnov test between a recent window and a reference sample from older observations. It is a practical detector when you want to identify changes in the distribution of a numeric stream.

In this example, KSWIN is used for **virtual concept drift** detection.

**Reference:** Raab, C., Heusinger, M., and Schleif, F.-M. (2020). *Reactive soft prototype computing for concept drift streams*. Neurocomputing, 416, 340-351. <doi:10.1016/j.neucom.2019.11.111>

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

![plot of chunk unnamed-chunk-4](fig/dfr_kswin/unnamed-chunk-4-1.png)


``` r
# Instantiate KSWIN with explicit window parameters.
model <- dfr_kswin(target_feat = "serie", window_size = 100, stat_size = 20, alpha = 1e-4)
```


``` r
# Run the sequential detection loop and record every drift alarm.
sim <- fit(stream_detection(model), serie$serie)
detection <- sim$events
```


``` r
# Print the drift positions detected by KSWIN.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 214 214  TRUE drift
## 323 323  TRUE drift
## 403 403  TRUE drift
```


``` r
# Overlay the detected drifts on the original numeric stream.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_kswin/unnamed-chunk-8-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:49:22.562996"
```

