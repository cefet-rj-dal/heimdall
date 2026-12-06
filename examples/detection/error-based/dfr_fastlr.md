---
title: "dfr_fastlr Example"
output:
  html_document:
    self_contained: true
---


# FastLR Example

`dfr_fastlr()` monitors a binary stream (such as model prediction errors `0`/`1`) by finding the best two-segment Bernoulli likelihood-ratio split over border indices with a `(1 - eps)` approximation guarantee. Because it monitors prediction errors, it detects **real concept drift**.

**Reference:** Tatti, N. (2019). *Fast Algorithm for Finding the Best Change Point in Binary Streams*. Joint European Conference on Machine Learning and Knowledge Discovery in Databases (ECML PKDD). <doi:10.1007/978-3-030-10925-7_38>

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
# Plot the binary stream monitored by FastLR.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")
```

![plot of chunk unnamed-chunk-4](fig/dfr_fastlr/unnamed-chunk-4-1.png)


``` r
# Instantiate the FastLR detector.
model <- dfr_fastlr()
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events
```


``` r
# Print the positions where FastLR detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 258 258  TRUE drift
```


``` r
# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_fastlr/unnamed-chunk-8-1.png)

