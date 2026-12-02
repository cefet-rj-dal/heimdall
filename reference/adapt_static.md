# Baseline: static model

Drift baseline that trains a model once and never adapts (lower bound).
A degenerate
[`adp_recurrent()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_recurrent.md):
no drift reaction
([`dfr_inactive()`](https://cefet-rj-dal.github.io/heimdall/reference/dfr_inactive.md)),
no concept reuse
([`concept_pool_inactive()`](https://cefet-rj-dal.github.io/heimdall/reference/concept_pool_inactive.md)),
frozen model
([`train_static()`](https://cefet-rj-dal.github.io/heimdall/reference/train_static.md)).

## Usage

``` r
adapt_static(
  method,
  train_size,
  memory = memory_undersampling(),
  warmup_size = 100L,
  th = NULL
)
```

## Arguments

- method:

  Classifier (e.g. `cla_nb`, `torch_cla_mlp`).

- train_size:

  Rows needed to train and the sliding-window size.

- memory:

  Memory prototype (default
  [`memory_undersampling()`](https://cefet-rj-dal.github.io/heimdall/reference/memory_undersampling.md)).

- warmup_size:

  Minimum rows to train (default 100).

- th:

  Decision threshold; `NULL` (default) learns the F1-optimal threshold.

## Value

An `adp_recurrent` object.
