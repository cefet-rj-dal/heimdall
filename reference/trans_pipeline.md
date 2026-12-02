# Transform pipeline

A
[`daltoolbox::dal_transform()`](https://rdrr.io/pkg/daltoolbox/man/dal_transform.html)
that chains a sequence of transforms.
[`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html) fits each step on
the output of the previous one, and
[`transform()`](https://rdrr.io/pkg/daltoolbox/man/transform.html)
applies the fitted steps in order. It lets a model take its
preprocessing as a configurable list of transforms instead of a fixed
one-hot-plus-normalization.

## Usage

``` r
trans_pipeline(steps)
```

## Arguments

- steps:

  A list of `dal_transform` objects (unfitted prototypes), applied in
  order.

## Value

A `trans_pipeline` object.

## Examples

``` r
library(daltoolbox)
pipe <- trans_pipeline(list(one_hot(), zscore()))
pipe <- fit(pipe, iris)
head(transform(pipe, iris))
#>   Sepal.Length Sepal.Width Petal.Length Petal.Width Species.setosa
#> 1   -0.8976739  1.01560199    -1.335752   -1.311052       1.409492
#> 2   -1.1392005 -0.13153881    -1.335752   -1.311052       1.409492
#> 3   -1.3807271  0.32731751    -1.392399   -1.311052       1.409492
#> 4   -1.5014904  0.09788935    -1.279104   -1.311052       1.409492
#> 5   -1.0184372  1.24503015    -1.335752   -1.311052       1.409492
#> 6   -0.5353840  1.93331463    -1.165809   -1.048667       1.409492
#>   Species.versicolor Species.virginica
#> 1         -0.7047458        -0.7047458
#> 2         -0.7047458        -0.7047458
#> 3         -0.7047458        -0.7047458
#> 4         -0.7047458        -0.7047458
#> 5         -0.7047458        -0.7047458
#> 6         -0.7047458        -0.7047458
```
