---
title: "dfr_page_hinkley Example"
output:
  html_document:
    self_contained: true
---


# Page-Hinkley Example

The Page-Hinkley test monitors cumulative deviations from a running mean and raises an alarm when those deviations become persistently large. It is a classical sequential change-point detector and a good tool for learning the idea of stream monitoring.

In this example, Page-Hinkley is used on a numeric stream, so the interpretation is **virtual concept drift**.

**Reference:** Page, E. S. (1954). *Continuous inspection schemes*. Biometrika, 41(1/2), 100-115. <doi:10.2307/2333009>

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

![plot of chunk unnamed-chunk-4](fig/dfr_page_hinkley/unnamed-chunk-4-1.png)


``` r
# Instantiate the Page-Hinkley detector, watching for both increases and decreases of the mean.
model <- dfr_page_hinkley(target_feat = "serie", min_instances = 10, delta = 2.0, threshold = 15, direction = "both")
```


``` r
# Run the sequential detection loop and record every drift alarm.
sim <- fit(stream_detection(model), serie$serie)
detection <- sim$events
```


``` r
# Print the drift positions detected by Page-Hinkley.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 202 202  TRUE drift
## 340 340  TRUE drift
## 409 409  TRUE drift
```


``` r
# Overlay the detected drifts on the original numeric stream.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_page_hinkley/unnamed-chunk-8-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:49:24.516921"
```

