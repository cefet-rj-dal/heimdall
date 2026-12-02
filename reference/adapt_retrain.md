# Baseline: periodic retraining

Drift baseline that retrains a single model from scratch on its sliding
window at every batch
([`train_retrain()`](https://cefet-rj-dal.github.io/heimdall/reference/train_retrain.md)),
with no drift reaction and no concept reuse.

## Usage

``` r
adapt_retrain(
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
