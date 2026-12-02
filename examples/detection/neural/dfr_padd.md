---
title: "dfr_padd Example"
output:
  html_document:
    self_contained: true
---
# Parallel Activations Drift Detector (PADD) Example

`dfr_padd()` passes incoming data chunks through a random, untrained neural network and applies repeated t-tests to compare the resulting output activations against those collected since the last drift. It detects **virtual concept drift** in multivariate streams without labels.

Reference: Komorniczak, J., and Ksieniewicz, P. (2024). *PADD: Parallel Activations Drift Detector*. arXiv:2404.07776.

## Learning goal

This example shows how to run `dfr_padd()` on a 10-feature chunked stream:

1. build 12 chunks of 200 observations where 3 of the 10 features shift at chunk 7;
2. fit `dfr_padd()` on the stream;
3. inspect the fraction of significant activation tests in `drifter_output$significant`;
4. plot the significance ratio across chunks against the threshold.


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
# 12 chunks of 200 observations; features 1..3 shift by +1 from chunk 7 onward.
x <- matrix(stats::rnorm(2400 * 10), ncol = 10)
x[1201:2400, 1:3] <- x[1201:2400, 1:3] + 1
stream <- as.data.frame(x)
```


``` r
# Fit PADD on the multivariate stream.
detector <- dfr_padd(
  chunk_size = 200,
  outputs = 12,
  replications = 12,
  sample_size = 50,
  alpha = 0.07,
  threshold = 0.19,
  seed = 1
)
```

```
## Error in `dfr_padd()`:
## ! could not find function "dfr_padd"
```

``` r
model <- fit(detector, stream)
```

```
## Error:
## ! object 'detector' not found
```


``` r
# Inspect evaluated chunks and detected drifts.
out <- model$drifter_output
```

```
## Error:
## ! object 'model' not found
```

``` r
evaluated <- which(!is.na(out$significant))
```

```
## Error:
## ! object 'out' not found
```

``` r
print(data.frame(idx = evaluated, significant = out$significant[evaluated]))
```

```
## Error:
## ! object 'evaluated' not found
```

``` r
drifts <- which(!is.na(out$significant) & out$significant > 0.19)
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
# Plot proportion of significant activations per chunk.
plot(evaluated / 200, out$significant[evaluated], type = "b",
     xlab = "Chunk index", ylab = "Significant fraction",
     main = "dfr_padd activation test ratio")
```

```
## Error:
## ! object 'evaluated' not found
```

``` r
abline(h = 0.19, col = "blue", lty = 2)
```

```
## Error in `int_abline()`:
## ! plot.new has not been called yet
```

``` r
for (idx in drifts) {
  abline(v = idx / 200, col = "red", lty = 2)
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
## [1] "Successfull run at 2026-12-02 09:11:34.253267"
```
