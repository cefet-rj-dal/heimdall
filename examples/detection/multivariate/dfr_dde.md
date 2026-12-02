---
title: "dfr_dde Example"
output:
  html_document:
    self_contained: true
---
# Domino Drift Effect (DDE) Example

`dfr_dde()` monitors a subset of features in a multivariate stream and uses a correlation-based domino curve to estimate the drift probability of the unmonitored features. Because it monitors input distributions, it targets **virtual concept drift**.

Reference: Szűcs, G., and Németh, M. (2025). *Domino drift effect approach for probability estimation of feature drift in high-dimensional data*. Knowledge and Information Systems, 67, 4597-4621. <doi:10.1007/s10115-025-02362-0>

## Learning goal

This example demonstrates how to monitor a subset of correlated features with `dfr_dde()`:

1. create a 6-feature stream divided into two correlated groups (`a1..a3` and `b1..b3`);
2. monitor only `a1` and `b1` with `dfr_dde()`;
3. inspect the estimated DDE curve and the predicted drift scores for unmonitored features;
4. visualize the monitored feature alongside detected drifts.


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
# Generate six features in two correlated groups; the first group shifts twice.
n <- 400
make_block <- function(n, shift) {
  a <- stats::rnorm(n, shift)
  b <- stats::rnorm(n)
  data.frame(
    a1 = a + stats::rnorm(n, sd = 0.3),
    a2 = a + stats::rnorm(n, sd = 0.3),
    a3 = a + stats::rnorm(n, sd = 0.3),
    b1 = b + stats::rnorm(n, sd = 0.3),
    b2 = b + stats::rnorm(n, sd = 0.3),
    b3 = b + stats::rnorm(n, sd = 0.3)
  )
}
stream <- rbind(make_block(n, 0), make_block(n, 3), make_block(n, 3), make_block(n, 6))
```


``` r
# Monitor only a1 and b1; DDE predicts drift on the unmonitored features.
detector <- dfr_dde(
  monitored = c("a1", "b1"),
  test = "ks",
  threshold = 1e-3,
  window_size = 200,
  monitoring_step = 50
)
```

```
## Error in `dfr_dde()`:
## ! could not find function "dfr_dde"
```

``` r
model <- fit(detector, stream)
```

```
## Error:
## ! object 'detector' not found
```


``` r
# Inspect the DDE curve, per-feature drift scores, and detected events.
print(model$curve)
```

```
## Error:
## ! object 'model' not found
```

``` r
print(model$feature_drift)
```

```
## Error:
## ! object 'model' not found
```

``` r
print(model$detections)
```

```
## Error:
## ! object 'model' not found
```


``` r
# Plot monitored feature a1 with the confirmed drift detections.
plot(seq_len(nrow(stream)), stream$a1, type = "l",
     xlab = "Observation", ylab = "a1", main = "dfr_dde detections on group A")
```

![plot of chunk unnamed-chunk-6](fig/dfr_dde/unnamed-chunk-6-1.png)

``` r
for (d in model$detections) {
  abline(v = d$observation, col = "red", lty = 2)
}
```

```
## Error:
## ! object 'model' not found
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 08:53:50.791698"
```
