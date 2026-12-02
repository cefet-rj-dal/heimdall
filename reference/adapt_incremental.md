# Baseline: incremental model

Drift baseline that updates a single model incrementally with each batch
([`train_incremental()`](https://cefet-rj-dal.github.io/heimdall/reference/train_incremental.md)),
with no drift reaction and no concept reuse (online learning).

## Usage

``` r
adapt_incremental(
  method,
  train_size,
  epochs = 5L,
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

- epochs:

  Epochs of each incremental update (default 5).

- memory:

  Memory prototype (default
  [`memory_undersampling()`](https://cefet-rj-dal.github.io/heimdall/reference/memory_undersampling.md)).

- warmup_size:

  Minimum rows to train (default 100).

- th:

  Decision threshold; `NULL` (default) learns the F1-optimal threshold.

## Value

An `adp_recurrent` object.
