---
title: "dfr_cosine Example"
output:
  html_document:
    self_contained: true
---
# Cosine Similarity Embedding Drift Example

`dfr_cosine()` monitors high-dimensional embedding vectors by computing the average cosine similarity of each incoming embedding against a baseline reference set, averaged over a window. When the window score drops below `threshold`, a **virtual concept drift** is reported.

Reference: Nigenda, D., Karnin, Z., Zafar, M. B., Ramesha, R., Tan, A., Donini, M., and Kenthapadi, K. (2022). *Amazon SageMaker Model Monitor: A System for Real-Time Insights into Deployed Machine Learning Models*. Proceedings of the 28th ACM SIGKDD Conference on Knowledge Discovery and Data Mining, 3671-3681. <doi:10.1145/3534678.3539145>

## Learning goal

This example shows how to monitor a stream of embedding vectors with `dfr_cosine()`:

1. build a baseline embedding matrix and a stream with a directional shift;
2. instantiate `dfr_cosine()` with the baseline reference;
3. run `fit()` over the stream and inspect `drifter_output$window_score`;
4. visualize the window similarity score and the detected drift points.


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
# Build a 20-dimensional baseline and a stream where half the coordinates flip sign after row 20.
baseline <- matrix(stats::rnorm(2000, mean = 2), ncol = 20)
normal_part <- matrix(stats::rnorm(400, mean = 2), ncol = 20)
flipped_part <- matrix(stats::rnorm(400, mean = 2), ncol = 20) %*% diag(rep(c(1, -1), each = 10))
stream <- as.data.frame(rbind(normal_part, flipped_part))
```


``` r
# Instantiate the cosine similarity drift detector and run it on the stream.
detector <- dfr_cosine(reference = baseline, window_size = 10, threshold = 0.5)
```

```
## Error in `dfr_cosine()`:
## ! could not find function "dfr_cosine"
```

``` r
model <- fit(detector, stream)
```

```
## Error:
## ! object 'detector' not found
```


``` r
# Inspect the evaluated windows and locate the drift alarms.
out <- model$drifter_output
```

```
## Error:
## ! object 'model' not found
```

``` r
print(out[!is.na(out$window_score), ])
```

```
## Error:
## ! object 'out' not found
```

``` r
drifts <- which(!is.na(out$window_score) & out$window_score < 0.5)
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
# Plot the per-observation cosine similarity and mark the detected drifts.
plot(seq_len(nrow(out)), out$score, type = "l",
     xlab = "Observation", ylab = "Cosine similarity",
     main = "dfr_cosine similarity score")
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
## [1] "Successfull run at 2026-12-02 08:53:50.627041"
```
