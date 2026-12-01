---
title: "dfr_llr2 Example"
output:
  html_document:
    self_contained: true
---
# LLR2 (Bayesian Network Log-Likelihood Ratio) Example

`dfr_llr2()` fits a semiparametric Bayesian network (`spbn()`) on an initial baseline and applies a chi-square test to the per-node log-likelihood ratio between a sliding window and a reference window. It detects **virtual concept drift** in multivariate streams, including changes in feature dependencies.

Reference: Sojo, L., Bielza, C., and Larrañaga, P. (2027). *LLR2: Unsupervised concept drift detection with semiparametric Bayesian networks*. Expert Systems with Applications.

## Learning goal

This example shows how to monitor correlated multivariate data with `dfr_llr2()`:

1. build a two-variable stream `(a, b)` where `b` shifts after row 2000;
2. fit `dfr_llr2()` with a 1000-row baseline and sliding windows of 200 rows;
3. inspect the reported drift positions;
4. visualize the shifted variable and the detected alarms.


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
# Correlated features (a, b); b shifts by +2 starting at observation 2001.
n <- 2600
a <- stats::rnorm(n)
b <- a + stats::rnorm(n, sd = 0.5)
b[2001:n] <- b[2001:n] + 2
stream <- data.frame(a = a, b = b)
```


``` r
# Fit LLR2 over the stream.
detector <- dfr_llr2(n_baseline = 1000, window_size = 200, step = 50)
model <- fit(detector, stream)
print(model$drifts)
```

```
## [[1]]
## [[1]]$observation
## [1] 2100
## 
## [[1]]$nodes
## [1] "b"
## 
## [[1]]$lambda
##         b 
## -3.678476 
## 
## [[1]]$p_value
##           b 
## 0.006680393
```


``` r
# Plot feature 'b' and overlay the detected drifts.
plot(seq_len(nrow(stream)), stream$b, pch = ".",
     xlab = "Observation", ylab = "b", main = "dfr_llr2 detections")
abline(v = 2000, col = "blue", lty = 2)
for (idx in model$drifts) {
  abline(v = idx, col = "red", lty = 2)
}
```

```
## Warning in int_abline(a = a, b = b, h = h, v = v, untf = untf, ...): NAs
## introduzidos por coerção
```

![plot of chunk unnamed-chunk-5](fig/dfr_llr2/unnamed-chunk-5-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-01 15:41:27.963772"
```
