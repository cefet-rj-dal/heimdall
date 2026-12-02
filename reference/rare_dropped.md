# Is a batch dropped by the admission policy?

Generic of the batch-admission activity: decide whether the current
batch is discarded.

## Usage

``` r
rare_dropped(policy, usable)
```

## Arguments

- policy:

  A
  [`rare_policy()`](https://cefet-rj-dal.github.io/heimdall/reference/rare_policy.md)
  object.

- usable:

  `TRUE` when the batch has enough positives (\>= 1%).

## Value

`TRUE` when the batch is dropped.
