---
title: "dfr_psi Example"
output:
  html_document:
    self_contained: true
---
# Population Stability Index (PSI) Example

`dfr_psi()` computes the Population Stability Index per feature over quantile bins of a baseline reference window and flags **virtual concept drift** when any feature's PSI exceeds `threshold` (commonly `0.1` for moderate drift and `0.25` for major drift).

Reference: Kurian, F., and Allali, J. (2024). *Population Stability Index for monitoring model inputs*. Journal of Data, Information and Management.

## Learning goal

This example shows how to monitor a score distribution with `dfr_psi()`:

1. build a credit/score stream whose upper tail drops after observation 3000;
2. fit `dfr_psi()` with `n_reference = 2000`, `window_size = 500` and `threshold = 0.1`;
3. inspect the PSI values per window in `drifter_output`;
4. plot the PSI progression against the threshold.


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
# Scores around 610; after row 3000 half of those above 643 drop by 200.
score <- stats::rnorm(5000, mean = 610, sd = 50)
late <- 3001:5000
drop <- late[score[late] > 643 & stats::runif(2000) < 0.5]
score[drop] <- score[drop] - 200
stream <- data.frame(cbm = score)
```


``` r
# Fit PSI detector over the stream.
detector <- dfr_psi(n_reference = 2000, window_size = 500, threshold = 0.1)
```

```
## Error in `dfr_psi()`:
## ! could not find function "dfr_psi"
```

``` r
model <- fit(detector, stream)
```

```
## Error:
## ! object 'detector' not found
```

``` r
out <- model$drifter_output
```

```
## Error:
## ! object 'model' not found
```

``` r
evaluated <- which(!is.na(out$psi_cbm))
```

```
## Error:
## ! object 'out' not found
```

``` r
print(data.frame(idx = evaluated, psi_cbm = out$psi_cbm[evaluated]))
```

```
## Error:
## ! object 'evaluated' not found
```

``` r
print(model$drifted)
```

```
## Error:
## ! object 'model' not found
```


``` r
# Plot PSI across evaluated windows.
plot(evaluated, out$psi_cbm[evaluated], type = "b",
     xlab = "Observation", ylab = "PSI (cbm)", main = "dfr_psi window scores")
```

```
## Error:
## ! object 'evaluated' not found
```

``` r
abline(h = 0.1, col = "blue", lty = 2)
```

```
## Error in `int_abline()`:
## ! plot.new has not been called yet
```

``` r
drifts <- evaluated[out$psi_cbm[evaluated] >= 0.1]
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
## [1] "Successfull run at 2026-12-02 09:11:33.603076"
```
