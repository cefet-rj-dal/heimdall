# Criterion to minimize when the check picks a concept

Generic of the concept ranker: given, for each candidate, its PSI and
its PSI/limit ratio, return the vector the check minimizes to choose the
answering concept.

## Usage

``` r
rank_criterion(ranker, psi, ratio)
```

## Arguments

- ranker:

  A
  [`concept_ranker()`](https://cefet-rj-dal.github.io/heimdall/reference/concept_ranker.md)
  object.

- psi:

  Numeric vector: the PSI of each candidate.

- ratio:

  Numeric vector: the PSI/limit ratio of each candidate.

## Value

The numeric vector to minimize.
