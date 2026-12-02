---
title: "dfr_mmqt Example"
output:
  html_document:
    self_contained: true
---
# Multimodal QuantTree (MMQT) Example

`dfr_mmqt()` fits one QuantTree histogram per modality discovered via k-means on initial training batches, then tests each incoming batch against its closest modality. It targets **virtual concept drift** in multimodal batch streams.

Reference: Stucchi, D., Carrera, D., and Boracchi, G. (2023). *Kernel-Based and QuantTree Multimodal Change Detection in Data Streams*. IEEE Transactions on Neural Networks and Learning Systems. <doi:10.1109/TNNLS.2022.3176731>

## Learning goal

This example demonstrates batch-wise multimodal monitoring with `dfr_mmqt()`:

1. build a 2D stream of batches alternating between two modes, where the first mode shifts after batch 50;
2. fit `dfr_mmqt()` on the stream;
3. inspect the discovered number of modalities and the flagged batches;
4. plot the batch test statistic against its threshold.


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
# Batches of 64 points alternating between two modes; mode 1 shifts after batch 50.
make_batch <- function(center) {
  data.frame(x = stats::rnorm(64, center), y = stats::rnorm(64, center))
}
centers <- c(rep(c(0, 4), 25), rep(c(1.5, 4), 10))
stream <- do.call(rbind, lapply(centers, make_batch))
```


``` r
# Fit MMQT on the multimodal batch stream.
detector <- dfr_mmqt(nu = 64, n_train_batches = 40, bins = 8, n_repeats = 2, n_sim = 1000, seed = 1)
```

```
## Error in `dfr_mmqt()`:
## ! could not find function "dfr_mmqt"
```

``` r
model <- fit(detector, stream)
```

```
## Error:
## ! object 'detector' not found
```

``` r
print(model$model$n_modalities)
```

```
## Error:
## ! object 'model' not found
```


``` r
# Identify batches whose statistic exceeded the threshold.
out <- model$drifter_output
```

```
## Error:
## ! object 'model' not found
```

``` r
evaluated <- which(!is.na(out$statistic))
```

```
## Error:
## ! object 'out' not found
```

``` r
drifts <- which(out$statistic > out$threshold)
```

```
## Error:
## ! object 'out' not found
```

``` r
print(drifts %/% 64)
```

```
## Error:
## ! object 'drifts' not found
```


``` r
# Plot batch test statistics and threshold.
plot(evaluated / 64, out$statistic[evaluated], type = "b",
     ylim = range(c(out$statistic[evaluated], out$threshold[evaluated]), na.rm = TRUE),
     xlab = "Batch index", ylab = "MMQT statistic", main = "dfr_mmqt batch statistics")
```

```
## Error:
## ! object 'evaluated' not found
```

``` r
lines(evaluated / 64, out$threshold[evaluated], col = "blue", lty = 2)
```

```
## Error:
## ! object 'evaluated' not found
```

``` r
for (idx in drifts) {
  abline(v = idx / 64, col = "red", lty = 2)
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
## [1] "Successfull run at 2026-12-02 09:11:33.411739"
```
