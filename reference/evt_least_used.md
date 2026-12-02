# Least used evictor

Used as the concept pool's `model_deleter`: returns the slot of the
stored concept that was active for the fewest batches (`qty`).

## Usage

``` r
evt_least_used()
```

## Value

A `evt_least_used` object.
