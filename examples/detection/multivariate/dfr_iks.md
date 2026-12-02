---
title: "dfr_iks Example"
output:
  html_document:
    self_contained: true
---
# Incremental Kolmogorov-Smirnov (IKS) Example

`dfr_iks()` maintains an incremental two-sample Kolmogorov-Smirnov test per feature on a treap with lazy propagation, comparing a reference sample against a sliding window in `O(log n)` per update. It targets **virtual concept drift**.

Reference: dos Reis, D. M., Flach, P., Matwin, S., and Batista, G. (2016). *Fast Unsupervised Online Drift Detection Using Incremental Kolmogorov-Smirnov Test*. Proceedings of the 22nd ACM SIGKDD Conference on Knowledge Discovery and Data Mining, 1545-1554. <doi:10.1145/2939672.2939836>

## Learning goal

This example shows how to monitor a multivariate stream with `dfr_iks()`:

1. build a two-feature stream where feature `a` shifts at observation 601;
2. fit `dfr_iks()` over the stream;
3. inspect the drift detections in `drifter_output`;
4. plot feature `a` with the detected drift positions.


``` r
# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)
```


``` r
# Fix the seed for reproducibility.
set.seed(1)
```


``` r
# Feature 'a' shifts mean by +1 after row 600; feature 'b' stays stationary.
data <- data.frame(
  a = c(stats::rnorm(600), stats::rnorm(600, mean = 1)),
  b = stats::rnorm(1200)
)
```


``` r
# Run IKS on the two-feature stream.
detector <- fit(dfr_iks(window_size = 100, seed = 1), data)
```

```
## Error in `dfr_iks()`:
## ! could not find function "dfr_iks"
```

``` r
drifts <- which(detector$drifter_output$drift)
```

```
## Error:
## ! object 'detector' not found
```

``` r
print(drifts)
```

```
## Error:
## ! object 'drifts' not found
```


``` r
# Plot feature 'a' and overlay the detected drifts.
plot(seq_len(nrow(data)), data$a, pch = ".",
     xlab = "Observation", ylab = "a", main = "dfr_iks detections")
abline(v = 600, col = "blue", lty = 2)
```

![plot of chunk unnamed-chunk-5](fig/dfr_iks/unnamed-chunk-5-1.png)

``` r
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}
```

```
## Error:
## ! object 'drifts' not found
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 08:53:51.169374"
```
