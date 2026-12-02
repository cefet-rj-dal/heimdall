# Memory with oversampling (SMOTE)

The training data is the observed data plus synthetic rows of the
minority class generated with the SMOTE family until both classes have
the same size, through
[`daltoolbox::bal_oversampling()`](https://rdrr.io/pkg/daltoolbox/man/bal_oversampling.html).
It receives the one-hot encoded data, so categorical features are
interpolated as dummy columns. Needs two classes and at least two rows
of the minority class; otherwise the training data is the observed data.

## Usage

``` r
memory_oversampling()
```

## Value

A `memory_oversampling` object.
