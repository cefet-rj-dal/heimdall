---
title: "dfr_eikmeans Example"
output:
  html_document:
    self_contained: true
---
# EI-kMeans Example

`dfr_eikmeans()` partitions the feature space using equal-intensity k-means clusters learned on an initial training window and tests each subsequent window against the reference histogram with Pearson's chi-square test. It detects **virtual concept drift** in multivariate streams.

Reference: Liu, A., Lu, J., and Zhang, G. (2021). *Concept drift detection via equal intensity k-means space partitioning*. IEEE Transactions on Cybernetics, 51(6), 3198-3211. <doi:10.1109/TCYB.2020.2983962>

## Learning goal

This example shows how to run `dfr_eikmeans()` on a 2D stream with a shifting cluster:

1. build a 2D stream where one cluster shifts after row 700;
2. fit `dfr_eikmeans()` on the stream;
3. inspect the window p-values in `drifter_output`;
4. plot the p-value trajectory and detected drift windows.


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
# Two clusters; after 700 rows the right cluster moves.
cluster <- function(n, x) data.frame(x1 = stats::rnorm(n, x), x2 = stats::rnorm(n))
stream <- rbind(cluster(350, 0), cluster(350, 5))[sample(700), ]
drifted <- rbind(cluster(150, 0), cluster(150, 6))[sample(300), ]
full_stream <- rbind(stream, drifted)
```


``` r
# Instantiate and run EI-kMeans over the stream.
detector <- dfr_eikmeans(n_train = 500, window_size = 100, k = 10, min_points = 20)
```

```
## Error in `dfr_eikmeans()`:
## ! could not find function "dfr_eikmeans"
```

``` r
model <- fit(detector, full_stream)
```

```
## Error:
## ! object 'detector' not found
```


``` r
# Inspect evaluated windows and detected drifts (p_value < 0.05).
out <- model$drifter_output
```

```
## Error:
## ! object 'model' not found
```

``` r
evaluated <- which(!is.na(out$p_value))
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
drifts <- which(out$p_value < 0.05)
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
# Plot chi-square statistic across evaluated windows and mark detected drifts.
plot(evaluated, out$statistic[evaluated], type = "b",
     xlab = "Observation", ylab = "Chi-square statistic",
     main = "dfr_eikmeans window test statistics")
```

```
## Error:
## ! object 'evaluated' not found
```

``` r
abline(v = 700, col = "blue", lty = 2)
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
## [1] "Successfull run at 2026-12-02 09:11:32.931602"
```
