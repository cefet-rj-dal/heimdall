---
title: "dfr_inactive Example"
output:
  html_document:
    self_contained: true
---
# Inactive Baseline Example

`dfr_inactive()` is a dummy detector that never reports a drift. It does not monitor anything; it exists as a lower baseline, so that the benefit of a real detector can be measured against a model that is never retrained.

## Learning goal

This example shows that the inactive baseline follows the same streaming loop as every other detector, so it can replace any detector in an experiment without changing the surrounding code.



``` r
# Load Heimdall and the synthetic stream example.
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
plot(x=seq_len(nrow(serie)), y=serie$serie)
```

![plot of chunk unnamed-chunk-4](fig/dfr_inactive/unnamed-chunk-4-1.png)


``` r
# Instantiate the inactive baseline.
model <- dfr_inactive()
```


``` r
# Run the usual streaming loop.
sim <- daltoolbox::fit(stream_detection(model), serie$serie)
detection <- sim$events
```


``` r
# The baseline never reports a drift, whatever the stream.
detection[detection$type == 'drift',]
```

```
## [1] idx   event type 
## <0 rows> (or 0-length row.names)
```

``` r
sum(detection$event)
```

```
## [1] 0
```


``` r
# The known change points are still there; the baseline simply ignores them.
plot(x=seq_len(nrow(serie)), y=serie$serie)
for (drift_index in which(serie$event)) {
  abline(v=drift_index, col='blue', lty=2)
}
```

![plot of chunk unnamed-chunk-8](fig/dfr_inactive/unnamed-chunk-8-1.png)


``` r
print(paste('Successfull run at', Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 15:53:08.795492"
```
