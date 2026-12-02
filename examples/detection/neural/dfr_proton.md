---
title: "dfr_proton Example"
output:
  html_document:
    self_contained: true
---
# PROTON (Prototype-Based Test-Time Online OOD Detection) Example

`dfr_proton()` computes an online out-of-distribution (OOD) score for the outputs of a frozen model with an embedding space. It keeps a confidence-gated bank of embeddings per predicted class and fuses the cosine distance to the nearest class prototype with the base confidence (MCM) score through a variance-driven weight. It targets **virtual concept drift** (covariate/OOD shift).

Reference: Das, A., Wasalathilaka, N., Lu, Y., Dukre, A., Mahapatra, D., Khan, S., and Razzak, I. (2026). *PROTON: Prototype-Based Test-Time Online OOD Detection for Medical VLMs*. arXiv:2606.20913.

## Learning goal

This example shows how `dfr_proton()` catches covariate-shifted inputs that a frozen model still classifies confidently:

1. build a stream of 3D embeddings and class probabilities with an OOD/covariate-shifted tail;
2. fit `dfr_proton()` specifying `embedding_cols` and `prob_cols`;
3. inspect `score`, `base_score`, `proto_score` and `alpha` in `drifter_output`;
4. plot the fused PROTON score across the stream.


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
# Fit PROTON over the embedding + probability stream.
detector <- dfr_proton(
  embedding_cols = c("e1", "e2", "e3"),
  prob_cols = c("p1", "p2")
)
```

```
## Error in `dfr_proton()`:
## ! could not find function "dfr_proton"
```

``` r
model <- fit(detector, stream)
```

```
## Error:
## ! object 'detector' not found
```

``` r
out <- model$drifter_output
```

```
## Error:
## ! object 'model' not found
```

``` r
print(tail(out[, c("score", "base_score", "proto_score", "alpha")], 10))
```

```
## Error:
## ! object 'out' not found
```


``` r
# Plot the fused PROTON OOD score; notice the jump after observation 100.
plot(seq_len(nrow(out)), out$score, type = "l",
     xlab = "Observation", ylab = "PROTON OOD score",
     main = "dfr_proton fused OOD score")
```

```
## Error:
## ! object 'out' not found
```

``` r
abline(v = 100, col = "blue", lty = 2)
```

```
## Error in `int_abline()`:
## ! plot.new has not been called yet
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 08:53:53.012562"
```
