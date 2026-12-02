---
title: "dfr_greedyks Example"
output:
  html_document:
    self_contained: true
---
# GreedyKS Example

`dfr_greedyks()` performs an online one-sample Kolmogorov-Smirnov test on arbitrarily large streams using a constant-memory bucket sketch (GreedyKS). It can compare incoming observations against a known reference CDF or one estimated from an initial reference window, targeting **virtual concept drift** (or **real concept drift** when given an error signal).

Reference: Cardoso, D. O., and Galeno, R. (2023). *GreedyKS: Online Kolmogorov-Smirnov test with constant memory*. Journal of Computational Science, 71, 102057. <doi:10.1016/j.jocs.2023.102057>

## Learning goal

This example shows how to monitor a univariate stream with `dfr_greedyks()`:

1. build a numeric stream with a shift in location;
2. instantiate `dfr_greedyks()` fitting the reference distribution to the initial observations;
3. run `fit()` and inspect the drift alarms and KS statistics;
4. overlay the detected drift points on the stream.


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
# Univariate stream whose mean shifts from 1.0 to 1.5 at observation 1001.
x <- c(stats::rnorm(1000, mean = 1, sd = 1), stats::rnorm(1500, mean = 1.5, sd = 1))
```


``` r
# Fit GreedyKS estimating a normal reference distribution from the first 300 points.
detector <- fit(dfr_greedyks(cdf = "norm", reference_size = 300, alpha = 0.01), x)
```

```
## Error in `dfr_greedyks()`:
## ! could not find function "dfr_greedyks"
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
# Plot the stream and mark the detected drifts.
plot(seq_along(x), x, pch = ".", xlab = "Observation", ylab = "Value",
     main = "dfr_greedyks detections")
abline(v = 1000, col = "blue", lty = 2)
```

![plot of chunk unnamed-chunk-5](fig/dfr_greedyks/unnamed-chunk-5-1.png)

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
## [1] "Successfull run at 2026-12-02 09:11:35.850486"
```
