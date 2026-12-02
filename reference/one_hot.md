# One-hot encoding (fitted)

A
[`daltoolbox::dal_transform()`](https://rdrr.io/pkg/daltoolbox/man/dal_transform.html)
that one-hot encodes the categorical columns (factor, character or
logical) of a data frame. It learns the categories at
[`fit()`](https://rdrr.io/pkg/daltoolbox/man/fit.html) and, at
[`transform()`](https://rdrr.io/pkg/daltoolbox/man/transform.html),
always produces the same columns: a category absent from a batch becomes
a zero column and an unseen category is ignored. Numeric columns are
kept unchanged. It is the default first step of the preprocessing of
[`adp_recurrent()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_recurrent.md).

## Usage

``` r
one_hot()
```

## Value

A `one_hot` object.

## Examples

``` r
library(daltoolbox)
oh <- fit(one_hot(), iris)
head(transform(oh, iris))
#>   Sepal.Length Sepal.Width Petal.Length Petal.Width Species.setosa
#> 1          5.1         3.5          1.4         0.2              1
#> 2          4.9         3.0          1.4         0.2              1
#> 3          4.7         3.2          1.3         0.2              1
#> 4          4.6         3.1          1.5         0.2              1
#> 5          5.0         3.6          1.4         0.2              1
#> 6          5.4         3.9          1.7         0.4              1
#>   Species.versicolor Species.virginica
#> 1                  0                 0
#> 2                  0                 0
#> 3                  0                 0
#> 4                  0                 0
#> 5                  0                 0
#> 6                  0                 0
```
