# Incremental training

Training activity that slides the concept's data window and updates the
model with the current batch only, keeping its weights and
preprocessing.

## Usage

``` r
train_incremental(epochs = NULL)
```

## Arguments

- epochs:

  Epochs of each incremental update. `NULL` (default) keeps the model's
  own `epochs`.

## Value

A `train_incremental` object.
