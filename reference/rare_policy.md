# Rare-batch admission

Base class of the batch-admission activity (scope:
[`drift_workflow()`](https://cefet-rj-dal.github.io/heimdall/reference/drift_workflow.md)):
what the line does with a labeled batch that has too few positives (\<
1% of its rows) to drive adaptation. The variants are
[`rare_keep()`](https://cefet-rj-dal.github.io/heimdall/reference/rare_keep.md)
(neutral: the batch is not dropped) and
[`rare_drop()`](https://cefet-rj-dal.github.io/heimdall/reference/rare_drop.md)
(the batch is discarded). In both, a rare batch that arrives before any
model is trained is only postponed, since no model can be trained on it
yet. New admission rules plug in by subclassing and implementing
[`rare_dropped()`](https://cefet-rj-dal.github.io/heimdall/reference/rare_dropped.md).

## Usage

``` r
rare_policy()
```

## Value

A `rare_policy` object.
