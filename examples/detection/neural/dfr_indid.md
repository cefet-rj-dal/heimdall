---
title: "dfr_indid Example"
output:
  html_document:
    self_contained: true
---
# InDiD (Instant Disorder Detection) Example

`dfr_indid()` wraps a sequence-to-sequence LSTM model trained with the InDiD (or BCE) loss (`indid()`) to output the probability of a change point at every step of an incoming stream. It detects **virtual concept drift**.

Reference: Romanenkova, E., Stepikin, A., Morozov, M., and Zaytsev, A. (2022). *InDiD: Instant disorder detection via a principled neural network*. Proceedings of the 30th ACM International Conference on Multimedia, 3152-3162. <doi:10.1145/3503161.3548182>

## Learning goal

This example shows the two-step workflow of `dfr_indid()`:

1. generate labelled training sequences and train an `indid()` model;
2. wrap the trained model in `dfr_indid()` and monitor a new stream;
3. inspect the step-by-step change probabilities in `drifter_output`;
4. plot the probability curve and the detected drift point.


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
# Build labelled training sequences (half with a change point, half stationary).
make_sequences <- function(n) {
  change <- sample(2:32, n, replace = TRUE)
  change[seq_len(n / 2)] <- 33
  x <- t(vapply(change, function(c) stats::rnorm(32, ifelse(seq_len(32) < c, 1, 6)), numeric(32)))
  labels <- t(vapply(change, function(c) (seq_len(32) >= c) * 1, numeric(32)))
  list(x = x, labels = labels)
}
train <- make_sequences(160)
```


``` r
# Train the InDiD model and monitor a new stream with a shift at observation 21.
indid_model <- indid(train$x, train$labels, T = 8, learning_rate = 0.02, epochs = 25, seed = 1)
```

```
## Error in `indid()`:
## ! could not find function "indid"
```

``` r
stream <- data.frame(value = c(stats::rnorm(20, mean = 1), stats::rnorm(12, mean = 6)))
detector <- fit(dfr_indid(indid_model, threshold = 0.5), stream)
```

```
## Error in `dfr_indid()`:
## ! could not find function "dfr_indid"
```


``` r
# Inspect probabilities and first drift alarm.
out <- detector$drifter_output
```

```
## Error:
## ! object 'detector' not found
```

``` r
drifts <- which(out$probability > 0.5)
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
# Plot the InDiD change probability curve.
plot(seq_len(nrow(out)), out$probability, type = "b", ylim = c(0, 1),
     xlab = "Observation", ylab = "Change probability", main = "dfr_indid output")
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
if (length(drifts) > 0) abline(v = drifts[1], col = "red", lty = 2)
```

```
## Error:
## ! object 'drifts' not found
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 08:53:52.555477"
```
