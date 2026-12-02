---
title: "Recurrent-concept model (REMIND-I) example"
output:
  html_document:
    self_contained: true
---
# Recurrent-concept model manager

`adp_recurrent()` is a drift-adaptive classifier that **stores and reuses concepts** across recurring
regimes: when a regime that was seen before comes back, the model reactivates the concept it had already
learned instead of training a new one from scratch. `recurrent_incremental()` is a ready-made derivation
of `adp_recurrent()` that reproduces the REMIND-I method with the published defaults (incremental
training of the active concept, a concept pool with a PSI selector and a learned limit).

This example contrasts it with the baseline `adapt_incremental()` (a single incrementally trained model,
no concept reuse) on a stream whose regime alternates `A -> B -> A`.

## Learning goal

See how the recurrent-concept model **reuses** a concept when an old regime returns (the answering
concept id cycles back), while a single-model baseline keeps one concept throughout.


``` r
# Load Heimdall and daltoolbox (for the base classifier).
library(heimdall)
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
# Fix the seed to make the example reproducible.
set.seed(1)
```


``` r
# Build a synthetic stream with a recurring regime: A -> B -> A.
# Each regime has its own feature shift and its own decision boundary, so a model
# trained for A does not fit B and vice versa.
gen_regime <- function(regime, n = 100) {
  x1 <- runif(n, -1, 1) + if (regime == "B") 0.8 else 0
  x2 <- runif(n, -1, 1)
  positive <- if (regime == "A") x2 > 0.3 else x2 < -0.3
  data.frame(x1 = x1, x2 = x2, target = factor(positive, levels = c(FALSE, TRUE)))
}

regimes <- rep(c("A", "B", "A"), each = 3)   # 9 batches of 100 rows (A,A,A,B,B,B,A,A,A)
batches <- lapply(regimes, gen_regime, n = 100)

features <- c("x1", "x2")
target   <- "target"
slevels  <- levels(batches[[1]]$target)
```


``` r
# A helper that streams the batches through a model and records, per batch,
# which concept answered (its id) and the aggregated F1.
run_stream <- function(model) {
  concept_id <- integer()
  f1 <- numeric()
  for (b in seq_along(batches)) {
    x <- batches[[b]][, features]
    y <- batches[[b]][, target, drop = FALSE]

    pred <- predict(model, x, type = "class")
    concept_id <- c(concept_id, attr(pred, "concept_uid"))

    truth <- as.logical(y[, 1])
    tp <- sum(pred & truth); fp <- sum(pred & !truth); fn <- sum(!pred & truth)
    f1 <- c(f1, f1_aggregate(tp, fp, fn))

    model <- fit(model, x, y)
  }
  data.frame(batch = seq_along(batches), regime = regimes,
             concept = concept_id, f1 = round(f1, 3))
}
```


``` r
# REMIND-I: recurrent-concept model with a PSI selector and a small pool.
remind <- recurrent_incremental(
  method         = cla_nb(target, slevels),
  train_size     = 250,
  numerical_cols = features,
  n_slots        = 4,
  n_tiles        = 5
)
res_remind <- run_stream(remind)
res_remind
```

```
##   batch regime concept    f1
## 1     1      A      NA 0.000
## 2     2      A      NA 0.000
## 3     3      A      NA 0.000
## 4     4      B       1 0.000
## 5     5      B       2 0.283
## 6     6      B       2 1.000
## 7     7      A       2 0.000
## 8     8      A       1 0.988
## 9     9      A       1 1.000
```


``` r
# Baseline: a single incrementally trained model (no concept reuse).
baseline <- adapt_incremental(
  method     = cla_nb(target, slevels),
  train_size = 250
)
res_base <- run_stream(baseline)
res_base
```

```
##   batch regime concept    f1
## 1     1      A      NA 0.000
## 2     2      A      NA 0.000
## 3     3      A      NA 0.000
## 4     4      B       1 0.000
## 5     5      B       1 1.000
## 6     6      B       1 1.000
## 7     7      A       1 0.000
## 8     8      A       1 0.963
## 9     9      A       1 0.980
```


``` r
# The recurrent model reuses a concept when regime A returns: the concept id
# that served the first A block reappears in the last A block. The baseline
# keeps a single concept the whole time.
cat("REMIND-I  concept ids:", paste(res_remind$concept, collapse = " "), "\n")
```

```
## REMIND-I  concept ids: NA NA NA 1 2 2 2 1 1
```

``` r
cat("baseline  concept ids:", paste(res_base$concept, collapse = " "), "\n")
```

```
## baseline  concept ids: NA NA NA 1 1 1 1 1 1
```
