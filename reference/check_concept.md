# Reuse a stored concept for the current batch

Generic called on drift: ask the pool's selector for a stored concept
that fits the current batch, or none (so a new concept is created).
[`concept_pool_inactive()`](https://cefet-rj-dal.github.io/heimdall/reference/concept_pool_inactive.md)
never reuses.

## Usage

``` r
check_concept(obj, X, y)
```

## Arguments

- obj:

  A
  [`concept_pool()`](https://cefet-rj-dal.github.io/heimdall/reference/concept_pool.md)
  (or
  [`concept_pool_inactive()`](https://cefet-rj-dal.github.io/heimdall/reference/concept_pool_inactive.md))
  object.

- X:

  Features of the current batch.

- y:

  Labels of the current batch.

## Value

`list(mm = <updated pool>, sc = <chosen concept or NULL>)`.
