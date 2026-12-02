---
title: "dfr_mcd Example"
output:
  html_document:
    self_contained: true
---
# Maximum Concept Discrepancy (MCD-DD) Example

`dfr_mcd()` trains a contrastive set encoder over sample sets drawn from sub-windows and signals **virtual concept drift** when the Maximum Concept Discrepancy (MCD) between consecutive sub-window concepts exceeds a learned quantile threshold.

Reference: Wan, K., Liang, Y., and Yoon, S. (2024). *Online drift detection with maximum concept discrepancy*. Proceedings of the 30th ACM SIGKDD Conference on Knowledge Discovery and Data Mining, 2924-2935. <doi:10.1145/3637528.3672016>

## Learning goal

This example shows how to run `dfr_mcd()` on a multivariate mixture stream:

1. build a 3D Gaussian mixture stream whose component weights shift mid-stream;
2. configure `dfr_mcd()` with compact window and network sizes for fast execution;
3. inspect `mcd` and `threshold` in `drifter_output`;
4. plot the MCD score against the learned threshold.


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
# Mixture of two 3D Gaussians whose weight changes after row 1200.
mixture <- function(n, p) {
  wide <- stats::runif(n) > p
  matrix(stats::rnorm(n * 3, 20, ifelse(wide, 50, 10)), n)
}
stream <- as.data.frame(rbind(mixture(1200, 0.2), mixture(800, 0.8)))
```


``` r
# Fit MCD-DD with compact sub-window and encoder parameters.
detector <- dfr_mcd(
  window_size = 400,
  n_sub = 5,
  m = 15,
  k = 6,
  hidden_size = 16,
  output_size = 16,
  epochs = 1,
  seed = 1
)
```

```
## Error in `dfr_mcd()`:
## ! could not find function "dfr_mcd"
```

``` r
model <- fit(detector, stream)
```

```
## Error:
## ! object 'detector' not found
```


``` r
# Inspect evaluated windows and detected drifts.
out <- model$drifter_output
```

```
## Error:
## ! object 'model' not found
```

``` r
evaluated <- which(!is.na(out$mcd))
```

```
## Error:
## ! object 'out' not found
```

``` r
print(data.frame(idx = evaluated, out[evaluated, ]))
```

```
## Error:
## ! object 'evaluated' not found
```

``` r
drifts <- which(out$mcd > out$threshold)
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
# Plot MCD score vs. threshold on evaluated windows.
plot(evaluated, out$mcd[evaluated], type = "b",
     ylim = range(c(out$mcd[evaluated], out$threshold[evaluated]), na.rm = TRUE),
     xlab = "Observation", ylab = "MCD", main = "dfr_mcd discrepancy vs. threshold")
```

```
## Error:
## ! object 'evaluated' not found
```

``` r
lines(evaluated, out$threshold[evaluated], col = "blue", lty = 2)
```

```
## Error:
## ! object 'evaluated' not found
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
## [1] "Successfull run at 2026-12-02 08:53:52.747302"
```
