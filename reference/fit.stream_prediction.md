# Run an online-prediction stream

Replays `data` in batches through the workflow of a
[`stream_prediction()`](https://cefet-rj-dal.github.io/heimdall/reference/stream_prediction.md)
object, scoring each batch prequentially (predict, then fit).

## Usage

``` r
# S3 method for class 'stream_prediction'
fit(obj, data, prediction = NULL, ...)
```

## Arguments

- obj:

  A
  [`stream_prediction()`](https://cefet-rj-dal.github.io/heimdall/reference/stream_prediction.md)
  object.

- data:

  The labelled stream as a data frame holding the `features` and
  `target` columns.

- prediction:

  Unused; kept for compatibility with the
  [`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html) generic.

- ...:

  optional arguments.

## Value

The updated `stream_prediction` object, with `results` (a data frame
with one row per batch: `batch`, `tp`, `fp`, `tn`, `fn`, `drifted`,
`elapsed`, `accuracy`, `precision`, `recall`, `f1`, and `concept` when
the workflow reports the concept that answered), `summary` (the
aggregated metrics, or `NULL` when `metrics = FALSE`) and `drifts` (the
1-based batch numbers where a drift fired).

## Examples

``` r
library(daltoolbox)
data(st_drift_examples)
df <- st_drift_examples$mv_real_drift
df$target <- factor(df$target)
wf <- adp_retrain(model = cla_dtree("target", levels(df$target)),
                  drift_method = dfr_ddm(), warmup_size = 100)
sim <- fit(stream_prediction(wf, features = c("serie1", "serie2"),
                             target = "target", batch_size = 50), df)
sim$results
#>    batch tp fp tn fn drifted      elapsed accuracy precision    recall
#> 1      1  0  0  0  0   FALSE 0.0007843971      NaN        NA        NA
#> 2      2  0  0  0  0   FALSE 0.0055859089      NaN        NA        NA
#> 3      3 28  3 19  0    TRUE 0.0053644180     0.94 0.9032258 1.0000000
#> 4      4  0  0  0  0   FALSE 0.0035607815      NaN        NA        NA
#> 5      5 21  6 23  0   FALSE 0.0039970875     0.88 0.7777778 1.0000000
#> 6      6  6 25  0 19    TRUE 0.0043003559     0.12 0.1935484 0.2400000
#> 7      7  0  0  0  0   FALSE 0.0036981106      NaN        NA        NA
#> 8      8 24  0 23  3   FALSE 0.0040881634     0.94 1.0000000 0.8888889
#> 9      9 21  0 23  6    TRUE 0.0044798851     0.88 1.0000000 0.7777778
#> 10    10  0  0  0  0   FALSE 0.0036113262      NaN        NA        NA
#>           f1
#> 1         NA
#> 2         NA
#> 3  0.9491525
#> 4         NA
#> 5  0.8750000
#> 6  0.2142857
#> 7         NA
#> 8  0.9411765
#> 9  0.8750000
#> 10        NA
```
