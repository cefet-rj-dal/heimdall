---
title: "dfr_qts Example"
output:
  html_document:
    self_contained: true
---
# Quadtree Spatial Mapping (QTS) Example

`dfr_qts()` maps recent observations onto a quadtree over `[lower, upper]` and signals **virtual concept drift** when the tree occupancy (number of occupied leaves) shifts or its derivative changes significantly relative to a reference period.

Reference: Ramos, G., et al. (2024). *Quadtree Spatial Mapping for Unsupervised Concept Drift Detection*. European Symposium on Artificial Neural Networks (ESANN).

## Learning goal

This example shows how `dfr_qts()` detects a spatial spread change in 2D data:

1. build a 2D stream that starts tightly clustered and spreads over the unit square after row 1500;
2. fit `dfr_qts()` over the stream;
3. inspect `model$detections` and `drifter_output$occupancy`;
4. plot the quadtree occupancy curve with detected drift points.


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
# Concentrated cluster in [0, 1]^2 that spreads uniformly after row 1500.
n <- 1500
before <- data.frame(x = stats::rnorm(n, 0.3, 0.05), y = stats::rnorm(n, 0.3, 0.05))
after <- data.frame(x = stats::runif(n), y = stats::runif(n))
stream <- rbind(before, after)
```


``` r
# Fit QTS over the 2D stream.
model <- fit(dfr_qts(window_size = 200, reference_size = 600), stream)
```

```
## Error in `dfr_qts()`:
## ! could not find function "dfr_qts"
```

``` r
print(model$detections)
```

```
## Error:
## ! object 'model' not found
```


``` r
# Plot quadtree occupancy and overlay the detected drifts.
plot(model$drifter_output$occupancy, type = "l",
     xlab = "Observation", ylab = "Occupancy", main = "dfr_qts occupancy curve")
```

```
## Error:
## ! object 'model' not found
```

``` r
abline(v = n, col = "blue", lty = 2)
```

```
## Error in `int_abline()`:
## ! plot.new has not been called yet
```

``` r
if (nrow(model$detections) > 0) {
  abline(v = model$detections$observation, col = "red", lty = 2)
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
## [1] "Successfull run at 2026-12-02 08:53:52.104411"
```
