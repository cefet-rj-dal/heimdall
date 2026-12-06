---
title: "dfr_greedyks Example"
output:
  html_document:
    self_contained: true
---


# GreedyKS Example

`dfr_greedyks()` performs an online one-sample Kolmogorov-Smirnov test on arbitrarily large streams using a constant-memory bucket sketch (GreedyKS). It can compare incoming observations against a known reference CDF or one estimated from an initial reference window, targeting **virtual concept drift** (or **real concept drift** when given an error signal).

**Reference:** Cardoso, D. O., and Galeno, R. (2023). *GreedyKS: Online Kolmogorov-Smirnov test with constant memory*. Journal of Computational Science, 71, 102057. <doi:10.1016/j.jocs.2023.102057>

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

![plot of chunk unnamed-chunk-4](fig/dfr_greedyks/unnamed-chunk-4-1.png)


``` r
# Instantiate GreedyKS, estimating a normal reference distribution from the first 30
# observations after each reset.
model <- dfr_greedyks(target_feat = "serie", cdf = "norm", reference_size = 30, alpha = 0.01)
```


``` r
# Run the sequential detection loop and record every drift alarm.
sim <- fit(stream_detection(model), serie$serie)
detection <- sim$events
```


``` r
# Print the drift positions detected by GreedyKS.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 101 101  TRUE drift
## 202 202  TRUE drift
## 309 309  TRUE drift
## 410 410  TRUE drift
```


``` r
# Overlay the detected drifts on the original numeric stream.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_greedyks/unnamed-chunk-8-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:49:22.18038"
```

