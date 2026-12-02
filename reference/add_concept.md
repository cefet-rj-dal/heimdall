# Store a concept in the pool

Generic called on drift: store the concept that was active into the pool
(a no-op for
[`concept_pool_inactive()`](https://cefet-rj-dal.github.io/heimdall/reference/concept_pool_inactive.md),
which never reuses concepts).

## Usage

``` r
add_concept(obj, concept)
```

## Arguments

- obj:

  A
  [`concept_pool()`](https://cefet-rj-dal.github.io/heimdall/reference/concept_pool.md)
  (or
  [`concept_pool_inactive()`](https://cefet-rj-dal.github.io/heimdall/reference/concept_pool_inactive.md))
  object.

- concept:

  The
  [`new_concept()`](https://cefet-rj-dal.github.io/heimdall/reference/new_concept.md)
  to store.

## Value

The updated pool.
