# Stream simulator for online prediction

Replays a labelled stream batch by batch through a drift-adaptation
workflow
([`adp_retrain()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_retrain.md)
or
[`adp_recurrent()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_recurrent.md)),
prequentially: each batch is first predicted with the model trained on
the previous batches, scored against the ground truth, and only then
fitted (which is when the workflow checks for drift and may retrain).
Each batch is therefore evaluated before it is learned from. It
encapsulates the online-prediction and concept-management loops the
examples used to hand-roll. Run it with
[`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html); read the
per-batch table from `obj$results`, the aggregated metrics from
`obj$summary`, and the batches where a drift fired from `obj$drifts`.

## Usage

``` r
stream_prediction(
  workflow,
  features,
  target,
  batch_size,
  th = NULL,
  metrics = TRUE,
  positive = 2
)
```

## Arguments

- workflow:

  A
  [`drift_workflow()`](https://cefet-rj-dal.github.io/heimdall/reference/drift_workflow.md)
  (an
  [`adp_retrain()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_retrain.md)
  or
  [`adp_recurrent()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_recurrent.md)).

- features:

  Character vector with the predictive feature column names.

- target:

  The class-label column name.

- batch_size:

  Number of rows per batch. A trailing partial batch is dropped.

- th:

  Decision threshold on the positive-class probability. Defaults to the
  workflow's own `th` when it has one, else 0.5.

- metrics:

  If `TRUE` (default), predict and score each batch (filling the
  confusion counts in `results` and the aggregated `summary`). If
  `FALSE`, only drive `fit` per batch (useful when only the drift alarms
  or the concept pool matter).

- positive:

  Index of the predicted-probability column counted as the positive
  class (default 2, the second class).

## Value

A `stream_prediction` object; run it with
[`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html).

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
sim$summary
#> $accuracy
#> [1] 0.752
#> 
#> $precision
#> [1] 0.7462687
#> 
#> $recall
#> [1] 0.78125
#> 
#> $f1
#> [1] 0.7633588
#> 
#> $drifts
#> [1] 3
#> 
#> $elapsed
#> [1] 0.02620745
#> 
```
