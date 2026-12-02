# Does the current batch record into the learned limits?

Generic of the recording activity: decide whether the current batch's
statistics enter the learned limits of the active concept.

## Usage

``` r
record_limits(policy, drifted, drift_method)
```

## Arguments

- policy:

  A
  [`record_policy()`](https://cefet-rj-dal.github.io/heimdall/reference/record_policy.md)
  object.

- drifted:

  `TRUE` when the detector flagged a drift on this batch.

- drift_method:

  The drift detector (its family decides whether a drift blocks
  recording).

## Value

`TRUE` when the batch records.
