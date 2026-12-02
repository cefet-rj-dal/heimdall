# Project a batch through a concept

Projects a batch into a concept's model input space with the concept's
fitted preprocessing pipeline (one-hot encoding then normalization, by
default). Shared by the model, the drift detector and the selectors, so
none of them reaches into the concept's internals.

## Usage

``` r
project(concept, data, ...)
```

## Arguments

- concept:

  A
  [`new_concept()`](https://cefet-rj-dal.github.io/heimdall/reference/new_concept.md)
  object with a fitted `pipeline`.

- data:

  Batch of features.

- ...:

  Not used.

## Value

The projected batch.
