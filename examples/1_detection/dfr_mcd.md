---
title: "dfr_mcd Example"
output:
  html_document:
    self_contained: true
---
# Maximum Concept Discrepancy (MCD-DD) Example

`dfr_mcd()` trains a contrastive set encoder over sample sets drawn from sub-windows and signals **virtual concept drift** when the Maximum Concept Discrepancy (MCD) between consecutive sub-window concepts exceeds a learned quantile threshold.

Reference: Wan, K., Liang, Y., and Yoon, S. (2024). *Online drift detection with maximum concept discrepancy*. Proceedings of the 30th ACM SIGKDD Conference on Knowledge Discovery and Data Mining, 2924-2935. <doi:10.1145/3637528.3672016>

## Learning goal

This example shows how to run `dfr_mcd()` on a multivariate mixture stream:

1. build a 3D Gaussian mixture stream whose component weights shift mid-stream;
2. configure `dfr_mcd()` with compact window and network sizes for fast execution;
3. inspect `mcd` and `threshold` in `drifter_output`;
4. plot the MCD score against the learned threshold.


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
# Mixture of two 3D Gaussians whose weight changes after row 1200.
mixture <- function(n, p) {
  wide <- stats::runif(n) > p
  matrix(stats::rnorm(n * 3, 20, ifelse(wide, 50, 10)), n)
}
stream <- as.data.frame(rbind(mixture(1200, 0.2), mixture(800, 0.8)))
```


``` r
# Fit MCD-DD with compact sub-window and encoder parameters.
detector <- dfr_mcd(
  window_size = 400,
  n_sub = 5,
  m = 15,
  k = 6,
  hidden_size = 16,
  output_size = 16,
  epochs = 1,
  seed = 1
)
model <- fit(detector, stream)
```


``` r
# Inspect evaluated windows and detected drifts.
out <- model$drifter_output
evaluated <- which(!is.na(out$mcd))
print(data.frame(idx = evaluated, out[evaluated, ]))
```

```
##       idx       mcd threshold
## 480   480 0.4394241 0.5962205
## 560   560 0.4576106 0.7877735
## 640   640 0.5925131 0.7501186
## 720   720 0.5243363 0.7262708
## 800   800 0.6186232 0.8028085
## 880   880 0.6058721 0.7621133
## 960   960 0.5651726 0.7866478
## 1040 1040 0.6512741 0.8094058
## 1120 1120 0.4299516 0.8438782
## 1200 1200 0.5421998 0.8447640
## 1280 1280 0.5529374 0.9119170
## 1360 1360 0.5138217 0.9753151
## 1440 1440 0.5127402 0.7493995
## 1520 1520 0.5621619 0.7434714
## 1600 1600 0.4735336 0.8193581
## 1680 1680 0.3961140 0.6695061
## 1760 1760 0.6246166 0.7466786
## 1840 1840 0.3948516 0.6692677
## 1920 1920 0.3483442 0.6867805
## 2000 2000 0.4027540 0.6669936
```

``` r
drifts <- which(out$mcd > out$threshold)
print(drifts)
```

```
## integer(0)
```


``` r
# Plot MCD score vs. threshold on evaluated windows.
plot(evaluated, out$mcd[evaluated], type = "b",
     ylim = range(c(out$mcd[evaluated], out$threshold[evaluated]), na.rm = TRUE),
     xlab = "Observation", ylab = "MCD", main = "dfr_mcd discrepancy vs. threshold")
lines(evaluated, out$threshold[evaluated], col = "blue", lty = 2)
```

![plot of chunk unnamed-chunk-6](fig/dfr_mcd/unnamed-chunk-6-1.png)

``` r
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-01 15:41:28.381818"
```
