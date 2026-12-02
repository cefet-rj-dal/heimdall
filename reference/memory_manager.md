# Memory

Data of a concept and how its training data is balanced.
`fit(memory, X, y)` stores the concept's data window (`X`, `y`).
`memory_balance(memory, X, y)` returns the training data of a full
training, from the one-hot encoded window; subclasses only change it.

## Usage

``` r
memory_manager()
```

## Value

A `memory_manager` object.
