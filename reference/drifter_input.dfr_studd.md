# Drifter monitoring input of STUDD

Inside a workflow such as
[`adp_retrain()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_retrain.md),
STUDD receives the batch features plus the batch labels under the
teacher's `attribute`, so that the teacher can be trained on the initial
window and retrained after every drift. The labels are never used for
the monitoring itself. With `fit_teacher = FALSE` only the features are
passed.

## Usage

``` r
# S3 method for class 'dfr_studd'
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

`list(value, rows)`, as
[`drifter_input()`](https://cefet-rj-dal.github.io/heimdall/reference/drifter_input.md).
