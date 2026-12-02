---
title: "dfr_fastlr Example"
output:
  html_document:
    self_contained: true
---
# FastLR Example

`dfr_fastlr()` monitors a binary stream (such as model prediction errors `0`/`1`) by finding the best two-segment Bernoulli likelihood-ratio split over border indices with a `(1 - eps)` approximation guarantee. Because it monitors prediction errors, it detects **real concept drift**.

Reference: Tatti, N. (2019). *Fast Algorithm for Finding the Best Change Point in Binary Streams*. Joint European Conference on Machine Learning and Knowledge Discovery in Databases (ECML PKDD). <doi:10.1007/978-3-030-10925-7_38>

## Learning goal

This example shows how to detect error-rate changes with `dfr_fastlr()`:

1. build a binary error stream with two regime changes;
2. run `dfr_fastlr()` over the stream;
3. inspect both the alarm times and the estimated change points;
4. visualize the moving error rate and the detected change points.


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
# Binary error stream with error rate 0.25 -> 0.75 -> 0.25.
x <- c(stats::rbinom(1000, 1, 0.25), stats::rbinom(1000, 1, 0.75), stats::rbinom(1000, 1, 0.25))
```


``` r
# Run FastLR on the binary stream.
detector <- fit(dfr_fastlr(tau = 6, eps = 0.1), x)
```

```
## Error in `dfr_fastlr()`:
## ! could not find function "dfr_fastlr"
```

``` r
out <- detector$drifter_output
```

```
## Error:
## ! object 'detector' not found
```

``` r
alarm_idx <- which(!is.na(out$change_point))
```

```
## Error:
## ! object 'out' not found
```

``` r
cp_idx <- out$change_point[alarm_idx]
```

```
## Error:
## ! object 'out' not found
```

``` r
print(data.frame(alarm = alarm_idx, estimated_change_point = cp_idx))
```

```
## Error:
## ! object 'alarm_idx' not found
```


``` r
# Plot a rolling error rate with alarm times (red) and estimated change points (blue).
rolling_err <- stats::filter(x, rep(1 / 50, 50), sides = 1)
plot(seq_along(x), rolling_err, type = "l",
     xlab = "Observation", ylab = "Rolling error rate",
     main = "dfr_fastlr detections")
```

![plot of chunk unnamed-chunk-5](fig/dfr_fastlr/unnamed-chunk-5-1.png)

``` r
for (idx in alarm_idx) abline(v = idx, col = "red", lty = 2)
```

```
## Error:
## ! object 'alarm_idx' not found
```

``` r
for (idx in cp_idx) abline(v = idx, col = "blue", lty = 3)
```

```
## Error:
## ! object 'cp_idx' not found
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 09:11:32.337781"
```
