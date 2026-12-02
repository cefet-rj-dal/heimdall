# Drift-adaptation workflow

Ancestor of the drift-adaptation workflows: the family of predictive
models that react to concept drift. Each concrete model is an
*experiment line* — a workflow of activities
(`detect -> manage -> train -> threshold -> record`) with its own
backbone. This base holds the shared process state (`drift_method`,
`warmup_size`, `verbose`, the sticky `drifted` flag) and the shared
drift step
([`drift_step()`](https://cefet-rj-dal.github.io/heimdall/reference/drift_step.md));
it does not own a concrete backbone. The two concrete lines are:

- [`adp_retrain()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_retrain.md):

  a single model, retrained when a drift is reported (formerly
  `stealthy`).

- [`adp_recurrent()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_recurrent.md):

  a repository of concepts that are stored and reused across recurring
  regimes (formerly `remind`).

## Usage

``` r
drift_workflow(drift_method, warmup_size = 100, verbose = FALSE)
```

## Arguments

- drift_method:

  The drift detector.

- warmup_size:

  Minimum number of rows before the detector runs.

- verbose:

  If `TRUE`, prints drift messages.

## Value

A `drift_workflow` object (the shared base; use
[`adp_retrain()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_retrain.md)
or
[`adp_recurrent()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_recurrent.md)).
