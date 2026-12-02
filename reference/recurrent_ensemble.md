# Recurrent-concept method, ensemble (REMIND-E)

The recurrent-concept method with frozen concepts
([`train_static()`](https://cefet-rj-dal.github.io/heimdall/reference/train_static.md)):
the pool keeps an ensemble of concepts, reusing (never updating) them
across recurring regimes. Reproduces REMIND-E with the published
defaults; a named derivation of
[`adp_recurrent()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_recurrent.md).

## Usage

``` r
recurrent_ensemble(
  method,
  train_size,
  numerical_cols = NULL,
  detector = dfr_passive(),
  n_slots = 20L,
  n_tiles = 5L,
  max_psi = NULL,
  tol_quantile = 0.8,
  memory = memory_undersampling(),
  warmup_size = 100L,
  th = NULL,
  check = NULL
)
```

## Arguments

- method:

  Classifier used by every concept (e.g. `torch_cla_mlp`).

- train_size:

  Rows needed to train a concept and the sliding-window size.

- numerical_cols:

  Numeric columns the PSI is computed on (`NULL`: all).

- detector:

  Drift detector (default
  [`dfr_passive()`](https://cefet-rj-dal.github.io/heimdall/reference/dfr_passive.md)).

- n_slots:

  Concept pool size (default 20).

- n_tiles:

  PSI bins (default 5).

- max_psi:

  Fixed PSI limit; `NULL` (default) learns it from the concept history.

- tol_quantile:

  Quantile of the learned PSI limit (default 0.8).

- memory:

  Memory prototype (default
  [`memory_undersampling()`](https://cefet-rj-dal.github.io/heimdall/reference/memory_undersampling.md)).

- warmup_size:

  Minimum rows to train, run the detector and apply the check (default
  100).

- th:

  Decision threshold; `NULL` (default) learns the F1-optimal threshold.

- check:

  `NULL` (default) disables the predict-time check; a
  [`slct_psi()`](https://cefet-rj-dal.github.io/heimdall/reference/slct_psi.md)
  enables it.

## Value

An `adp_recurrent` object.
