---
title: "dfr_passive Example"
output:
  html_document:
    self_contained: true
---


# Passive Baseline Example

`dfr_passive()` is a dummy detector that reports a drift on every observation. It does not monitor anything; it exists as an upper baseline for adaptation: a model wrapped with it is retrained on every batch, which is what a passive (blind) adaptation strategy does.

**Reference:** Gama, J., Žliobaitė, I., Bifet, A., Pechenizkiy, M., and Bouchachia, A. (2014). *A survey on concept drift adaptation*. ACM Computing Surveys, 46(4), 1-37. <doi:10.1145/2523813>

## Learning goal

This example shows that the passive baseline follows the same streaming loop as every other detector, and that it signals a drift at every step.


``` r
# Load Heimdall and the synthetic stream example.
library(daltoolbox)
library(heimdall)
```


``` r
# Fix the seed for reproducibility.
seed <- 1
set.seed(seed)
```


``` r
# Load the univariate numeric stream used in this example.
data(st_drift_examples)
serie <- st_drift_examples$uv_virtual_drift
```


``` r
# Plot the stream; it has four known change points.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
```

![plot of chunk unnamed-chunk-4](fig/dfr_passive/unnamed-chunk-4-1.png)


``` r
# Instantiate the passive baseline.
model <- dfr_passive()
```


``` r
# Run the usual streaming loop.
sim <- fit(stream_detection(model), serie$serie)
detection <- sim$events
```


``` r
# The baseline reports a drift on every observation.
print(sum(detection$event))
```

```
## [1] 500
```

``` r
print(nrow(serie))
```

```
## [1] 500
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:48:14.751523"
```

