# Redundant evictor

Used as the concept pool's `model_deleter`: finds the pair of stored
concepts whose memories are the most similar (smallest PSI) and returns
the slot of the less used of the two, so the repository keeps one
representative of each regime. Concepts active for fewer than `min_qty`
batches are protected. With fewer than two eligible concepts, behaves as
[`evt_least_used()`](https://cefet-rj-dal.github.io/heimdall/reference/evt_least_used.md).

## Usage

``` r
evt_redundant(numerical_cols = NULL, n_tiles = 10, min_qty = 5)
```

## Arguments

- numerical_cols:

  Names of the numerical features (see
  [`slct_psi()`](https://cefet-rj-dal.github.io/heimdall/reference/slct_psi.md)).

- n_tiles:

  Number of quantile bins of the numerical PSI.

- min_qty:

  Minimum number of active batches for a concept to be eligible for
  removal.

## Value

A `evt_redundant` object.
