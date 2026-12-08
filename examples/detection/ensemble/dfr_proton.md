---
title: "dfr_proton Example"
output:
  html_document:
    self_contained: true
---


# PROTON (Prototype-Based Test-Time Online OOD Detection) Example

`dfr_proton()` computes an online out-of-distribution (OOD) score for the outputs of a frozen model with an embedding space. It keeps a confidence-gated bank of embeddings per predicted class and fuses the cosine distance to the nearest class prototype with the base confidence (MCM) score through a variance-driven weight. It targets **virtual concept drift** (covariate/OOD shift).

**Reference:** Das, A., Wasalathilaka, N., Lu, Y., Dukre, A., Mahapatra, D., Khan, S., and Razzak, I. (2026). *PROTON: Prototype-Based Test-Time Online OOD Detection for Medical VLMs*. arXiv:2606.20913.

## Learning goal

This example is a compact template for prototype-based online OOD monitoring with Heimdall. It shows how `dfr_proton()` catches covariate-shifted inputs that a frozen model still classifies confidently:

1. build a stream of 3D embeddings and class probabilities with an OOD/covariate-shifted tail starting at observation 101;
2. fit `dfr_proton()` specifying `embedding_cols` and `prob_cols`;
3. inspect `score`, `base_score`, `proto_score` and `alpha` in `drifter_output`;
4. plot the fused PROTON score across the stream.


``` r
# Load daltoolbox and Heimdall.
library(daltoolbox)
```

```
## 
## Attaching package: 'daltoolbox'
```

```
## The following object is masked from 'package:base':
## 
##     transform
```

``` r
library(heimdall)
```


``` r
# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)
```


``` r
# Two in-distribution classes followed by 20 covariate-shifted inputs with high confidence.
make_rows <- function(n, center, p1) {
  e <- sweep(matrix(stats::rnorm(3 * n, sd = 0.05), n), 2, center, "+")
  data.frame(e1 = e[, 1], e2 = e[, 2], e3 = e[, 3], p1 = p1, p2 = 1 - p1)
}

stream <- rbind(
  make_rows(50, c(1, 0, 0), 0.9),
  make_rows(50, c(0, 1, 0), 0.1),
  make_rows(20, c(0, 0, 1), 0.9)
)
```


``` r
# Instantiate and fit PROTON over the embedding + probability stream.
detector <- dfr_proton(
  embedding_cols = c("e1", "e2", "e3"),
  prob_cols = c("p1", "p2")
)
model <- fit(detector, stream)
out <- model$drifter_output
tail(out[, c("score", "base_score", "proto_score", "alpha")], 10)
```

```
##          score base_score proto_score     alpha
## 111 -0.3211684       -0.9   0.7648346 0.6523188
## 112 -0.3123952       -0.9   0.7900679 0.6523188
## 113 -0.3099895       -0.9   0.7969871 0.6523188
## 114 -0.3127683       -0.9   0.7889948 0.6523188
## 115 -0.3297136       -0.9   0.7402567 0.6523188
## 116 -0.3537017       -0.9   0.6712624 0.6523188
## 117 -0.3339388       -0.9   0.7281044 0.6523188
## 118 -0.3465035       -0.9   0.6919657 0.6523188
## 119 -0.3306199       -0.9   0.7376500 0.6523188
## 120 -0.3682943       -0.9   0.6292911 0.6523188
```


``` r
# Plot the fused PROTON OOD score; notice the jump after observation 100.
plot(
  seq_len(nrow(out)),
  out$score,
  type = "l",
  xlab = "Observation",
  ylab = "PROTON OOD score",
  main = "dfr_proton fused OOD score"
)
abline(v = 100, col = "red", lty = 2)
```

![plot of chunk unnamed-chunk-5](fig/dfr_proton/unnamed-chunk-5-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-08 02:38:24.168787"
```
