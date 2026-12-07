# Stream simulator for drift detection

Replays a stream through a single detector one observation at a time,
resetting it after each alarm, so that every drift point in the stream
is found. It encapsulates the sequential detection loop the examples
used to hand-roll:


     output <- list(obj = model, drift = FALSE)
     for (i in seq_len(nrow(serie))) {
       output <- update_state(output$obj, serie$serie[i])
       if (output$drift) output$obj <- reset_state(output$obj)
     }

Run it with [`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html); read
the alarms from `obj$drifts` and the per-observation log from
`obj$events`.

## Usage

``` r
stream_detection(detector, reset_on_drift = TRUE)
```

## Arguments

- detector:

  A
  [`drifter()`](https://cefet-rj-dal.github.io/heimdall/reference/drifter.md)
  detector. It is reset once at the start of
  [`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html), so repeated
  runs are deterministic.

- reset_on_drift:

  If `TRUE` (default), the detector is reset after each alarm so the
  whole stream is scanned for every drift point; if `FALSE`, the
  detector keeps running after the first alarm (its sticky `drifted`
  flag stays set), matching a single
  [`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html) of the
  detector.

## Value

A `stream_detection` object; run it with
[`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html).

## Examples

``` r
library(daltoolbox)
data(st_drift_examples)
serie <- st_drift_examples$uv_virtual_drift$serie
sim <- fit(stream_detection(dfr_adwin(target_feat = "serie")), serie)
sim$drifts
#> [1] 224 352 448
```
