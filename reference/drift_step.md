# Run the drift detector on a batch

The shared drift step of the drift-adaptation workflows: builds the
signal the detector monitors with
[`drifter_input()`](https://cefet-rj-dal.github.io/heimdall/reference/drifter_input.md),
feeds the detector, reads whether it drifted and resets it on a drift.
It keeps the model wrappers from duplicating the detect-and-reset logic.

## Usage

``` r
drift_step(drift_method, ctx)
```

## Arguments

- drift_method:

  The drift detector.

- ctx:

  The context passed to
  [`drifter_input()`](https://cefet-rj-dal.github.io/heimdall/reference/drifter_input.md):
  `features` (the projected batch) and, for error-based detectors,
  `model`, `y` and `th` (and the wrapper's `target_uni`).

## Value

A list with the updated `drift_method` (reset when it drifted), the
logical `drifted`, the `rows` the monitored signal covers and the
`drifter_output` produced on this batch (captured before the reset, for
diagnostics).
