# Evictor

Base class of the evictors, the concept pool's `model_deleter`: when
every slot is used and a new concept must be stored, an evictor chooses
the slot to replace.

## Usage

``` r
evictor()
```

## Value

An `evictor` object.
