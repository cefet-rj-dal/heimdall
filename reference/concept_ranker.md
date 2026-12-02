# Concept ranker

Base class of the concept rankers: how the `check` of
[`adp_recurrent()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_recurrent.md)
picks, at predict time, the concept to answer among the candidates it
scored by PSI against their memory. The variants are
[`rank_ratio()`](https://cefet-rj-dal.github.io/heimdall/reference/rank_ratio.md)
(smallest PSI/limit) and
[`rank_psi()`](https://cefet-rj-dal.github.io/heimdall/reference/rank_psi.md)
(smallest PSI). New criteria plug in by subclassing and implementing
[`rank_criterion()`](https://cefet-rj-dal.github.io/heimdall/reference/rank_criterion.md).

## Usage

``` r
concept_ranker()
```

## Value

A `concept_ranker` object.
