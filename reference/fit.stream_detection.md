# Run a detection stream

Replays `data` through the detector of a
[`stream_detection()`](https://cefet-rj-dal.github.io/heimdall/reference/stream_detection.md)
object, recording every alarm and resetting the detector after each one
(unless `reset_on_drift` is `FALSE`).

## Usage

``` r
# S3 method for class 'stream_detection'
fit(obj, data, prediction = NULL, ...)
```

## Arguments

- obj:

  A
  [`stream_detection()`](https://cefet-rj-dal.github.io/heimdall/reference/stream_detection.md)
  object.

- data:

  The stream: a numeric vector (one observation per element, for
  distribution-based and error-based detectors) or a data frame (one
  observation per row, for multivariate detectors).

- prediction:

  Unused; kept for compatibility with the
  [`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html) generic.

- ...:

  optional arguments.

## Value

The updated `stream_detection` object, with `drifts` (the 1-based
positions where a drift fired) and `events` (a data frame with `idx`,
`event` and `type`, one row per observation).

## Examples

``` r
library(daltoolbox)
data(st_drift_examples)
serie <- st_drift_examples$uv_virtual_drift$serie
sim <- fit(stream_detection(dfr_adwin(target_feat = "serie")), serie)
sim$events[sim$events$type == "drift", ]
#>     idx event  type
#> 224 224  TRUE drift
#> 352 352  TRUE drift
#> 448 448  TRUE drift
```
