# Selector

Base class of the selectors, the concept pool's `model_selector`: on
drift, a selector chooses, among the stored concepts, the one that fits
the current batch (or none, so a new concept is created). A selector
accepts a stored concept when a statistic between the batch and the
concept is within a limit (see
[`learned_limit()`](https://cefet-rj-dal.github.io/heimdall/reference/learned_limit.md)):
either fixed, or the `tol_quantile` quantile of the statistics recorded
on the batches that belonged to the concept (see
[`update_concept()`](https://cefet-rj-dal.github.io/heimdall/reference/update_concept.md)
and
[`concept_pool()`](https://cefet-rj-dal.github.io/heimdall/reference/concept_pool.md)).
Choosing the slot to *replace* when the pool is full is a different
role, the
[`evictor()`](https://cefet-rj-dal.github.io/heimdall/reference/evictor.md).

## Usage

``` r
selector()
```

## Value

A `selector` object.
