# Drifter monitoring input

Builds the signal a detector monitors from a prepared batch, so that
model wrappers (such as
[`adp_retrain()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_retrain.md)
and
[`adp_recurrent()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_recurrent.md))
feed every detector family the same way, without branching on the
detector's class. Each family implements its own method; a new detector
inherits the right behaviour by belonging to a family (`error_based`,
`dist_based`, `mv_dist_based`, `multi_criteria`) or falls back to the
default, which feeds the whole batch (this also covers the `dummy`
baselines
[`dfr_passive()`](https://cefet-rj-dal.github.io/heimdall/reference/dfr_passive.md)
and
[`dfr_inactive()`](https://cefet-rj-dal.github.io/heimdall/reference/dfr_inactive.md),
whose own
[`update_state()`](https://cefet-rj-dal.github.io/heimdall/reference/update_state.md)
decides whether a drift is reported).

## Usage

``` r
drifter_input(obj, ctx)
```

## Arguments

- obj:

  Drifter object.

- ctx:

  A list with the prepared batch and the prediction context: `features`
  (the one-hot encoded, normalized batch) and, for error-based
  detectors, `model`, `y` (labels) and `th` (threshold). A wrapper may
  set `target_uni = TRUE` so a univariate distance detector monitors the
  binary label instead of a feature.

## Value

A list with `value`, the signal passed to
[`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html), and `rows`, the
indices of the batch rows that `value` covers (every row, except
error-based detectors, which skip rows without a prediction).

## Examples

``` r
ctx <- list(features = data.frame(a = rnorm(10), b = rnorm(10)))
drifter_input(dfr_inactive(), ctx)$rows
#>  [1]  1  2  3  4  5  6  7  8  9 10
```
