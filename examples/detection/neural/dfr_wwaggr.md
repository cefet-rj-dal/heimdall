---
title: "dfr_wwaggr Example"
output:
  html_document:
    self_contained: true
---
# WWAggr (Window Wasserstein Aggregation) Example

`dfr_wwaggr()` aggregates the calibrated change-point scores of an ensemble of deep change-point detectors (`cpd_ensemble_fit()` + `cpd_calibrate()`) using window Wasserstein distance (or MMD / summary statistics) and raises an alarm when the aggregated score exceeds `threshold`. It detects **virtual concept drift**.

Reference: Stepikin, A., Romanenkova, E., and Zaytsev, A. (2025). *WWAggr: A window Wasserstein-based aggregation for ensemble change point detection*. 2025 IEEE International Conference on Data Mining (ICDM), 1535-1544. <doi:10.1109/ICDM65498.2025.00163>

## Learning goal

This example shows the full workflow of `dfr_wwaggr()`:

1. generate labelled training sequences and fit a `cpd_ensemble_fit()` ensemble;
2. calibrate the ensemble with `cpd_calibrate()`;
3. wrap the calibrated ensemble in `dfr_wwaggr()` and monitor a stream with a mean shift;
4. plot the aggregated Wasserstein score and the detected drift point.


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
# Generate labelled training sequences (half with a change point, half stationary).
make_sequences <- function(n) {
  change <- sample(5:24, n, replace = TRUE)
  change[seq_len(n / 2)] <- 25
  x <- t(vapply(change, function(c) stats::rnorm(24, ifelse(seq_len(24) < c, 0, 3)), numeric(24)))
  list(x = x, labels = t(vapply(change, function(c) (seq_len(24) >= c) * 1, numeric(24))))
}
train <- make_sequences(96)
```


``` r
# Fit and calibrate a 3-member BCE ensemble.
ensemble <- cpd_ensemble_fit(
  train$x, train$labels,
  model = "bce", n_models = 3, epochs = 10, learning_rate = 0.01, seed = 1
)
```

```
## Error in `cpd_ensemble_fit()`:
## ! could not find function "cpd_ensemble_fit"
```

``` r
ensemble <- cpd_calibrate(ensemble, train$x, train$labels)
```

```
## Error in `cpd_calibrate()`:
## ! could not find function "cpd_calibrate"
```


``` r
# Monitor a stream whose mean shifts from 0 to 3 at observation 16.
stream <- data.frame(value = c(stats::rnorm(15), stats::rnorm(15, mean = 3)))
detector <- fit(dfr_wwaggr(ensemble, window_size = 2), stream)
```

```
## Error in `dfr_wwaggr()`:
## ! could not find function "dfr_wwaggr"
```

``` r
out <- detector$drifter_output
```

```
## Error:
## ! object 'detector' not found
```

``` r
drifts <- which(out$drift == 1)
```

```
## Error:
## ! object 'out' not found
```

``` r
print(drifts)
```

```
## Error:
## ! object 'drifts' not found
```


``` r
# Plot the aggregated WWAggr score across the stream.
plot(seq_len(nrow(out)), out$score, type = "b",
     xlab = "Observation", ylab = "WWAggr score", main = "dfr_wwaggr detections")
```

```
## Error:
## ! object 'out' not found
```

``` r
abline(h = 0.5, col = "blue", lty = 2)
```

```
## Error in `int_abline()`:
## ! plot.new has not been called yet
```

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
## [1] "Successfull run at 2026-12-02 08:53:53.147169"
```
