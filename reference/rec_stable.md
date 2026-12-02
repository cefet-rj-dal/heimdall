# Record only on stable batches

Recording activity that keeps a batch out of the learned limits when a
real (non-passive) detector flagged a drift on it; passive detectors
never block recording.

## Usage

``` r
rec_stable()
```

## Value

A `rec_stable` object.
