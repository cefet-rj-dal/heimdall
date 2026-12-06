---
title: "dfr_onlinebcp Example"
output:
  html_document:
    self_contained: true
---


# Online Bayesian Change Point (onlineBcp) Example

`dfr_onlinebcp()` maintains the online posterior distribution of the most recent change point under a normal model with a normal-inverse-gamma prior and geometric prior on segment lengths. It detects **virtual concept drift** in univariate numeric streams.

**Reference:** Xu, J., Yigiter, A., and Chen, J. (2022). *onlineBcp: An R package for online Bayesian change point detection*. SoftwareX, 18, 101040. <doi:10.1016/j.softx.2022.101040>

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

![plot of chunk unnamed-chunk-4](fig/dfr_onlinebcp/unnamed-chunk-4-1.png)


``` r
# Instantiate onlineBcp with the posterior threshold used to signal a change point
# and a normal-inverse-gamma prior (alpha, beta) suited to the scale of the stream.
model <- dfr_onlinebcp(target_feat = "serie", theta = 0.99, threshold = 0.3, alpha = 10.0, beta = 10.0)
```


``` r
# Run the sequential detection loop and record every drift alarm.
sim <- fit(stream_detection(model), serie$serie)
detection <- sim$events
```


``` r
# Print the drift positions detected by onlineBcp.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 115 115  TRUE drift
## 201 201  TRUE drift
## 414 414  TRUE drift
```


``` r
# Overlay the detected drifts on the original numeric stream.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_onlinebcp/unnamed-chunk-8-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:49:24.159127"
```

