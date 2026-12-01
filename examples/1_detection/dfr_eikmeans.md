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
model <- fit(detector, full_stream)
```


``` r
# Inspect evaluated windows and detected drifts (p_value < 0.05).
out <- model$drifter_output
evaluated <- which(!is.na(out$p_value))
print(data.frame(idx = evaluated, out[evaluated, ]))
```

```
##       idx statistic      p_value
## 600   600  6.431211 6.961046e-01
## 700   700  4.479228 8.771424e-01
## 800   800 20.908387 1.306347e-02
## 900   900 45.834475 6.463451e-07
## 1000 1000 35.751344 4.388297e-05
```

``` r
drifts <- which(out$p_value < 0.05)
print(drifts)
```

```
## [1]  800  900 1000
```


``` r
# Plot chi-square statistic across evaluated windows and mark detected drifts.
plot(evaluated, out$statistic[evaluated], type = "b",
     xlab = "Observation", ylab = "Chi-square statistic",
     main = "dfr_eikmeans window test statistics")
abline(v = 700, col = "blue", lty = 2)
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-6](fig/dfr_eikmeans/unnamed-chunk-6-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-01 15:41:22.754014"
```
