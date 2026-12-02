---
title: "dfr_onlinebcp Example"
output:
  html_document:
    self_contained: true
---
# Online Bayesian Change Point (onlineBcp) Example

`dfr_onlinebcp()` maintains the online posterior distribution of the most recent change point under a normal model with a normal-inverse-gamma prior and geometric prior on segment lengths. It detects **virtual concept drift** in univariate numeric streams.

Reference: Xu, J., Yigiter, A., and Chen, J. (2022). *onlineBcp: An R package for online Bayesian change point detection*. SoftwareX, 18, 101040. <doi:10.1016/j.softx.2022.101040>

## Learning goal

This example shows how to detect change points with `dfr_onlinebcp()`:

1. create a univariate stream with a shift in mean;
2. run `dfr_onlinebcp()` on the stream;
3. inspect the estimated change points (`model$changepoints`) and posterior probabilities;
4. plot the stream with detected change points overlaid.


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
# Univariate stream with a mean shift at observation 101.
data <- data.frame(serie = c(stats::rnorm(100, mean = 0), stats::rnorm(100, mean = 3)))
```


``` r
# Run onlineBcp on the stream.
model <- fit(dfr_onlinebcp(target_feat = "serie", theta = 0.95, threshold = 0.7), data)
```

```
## Error in `dfr_onlinebcp()`:
## ! could not find function "dfr_onlinebcp"
```

``` r
print(model$changepoints)
```

```
## Error:
## ! object 'model' not found
```


``` r
# Plot the stream and mark detected change points.
plot(seq_len(nrow(data)), data$serie, type = "l",
     xlab = "Observation", ylab = "serie", main = "dfr_onlinebcp detections")
abline(v = 100, col = "blue", lty = 2)
```

![plot of chunk unnamed-chunk-5](fig/dfr_onlinebcp/unnamed-chunk-5-1.png)

``` r
for (idx in model$changepoints) {
  abline(v = idx, col = "red", lty = 2)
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
## [1] "Successfull run at 2026-12-02 08:54:27.226024"
```
