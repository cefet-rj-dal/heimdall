# Predict with REMIND

Predict with REMIND

## Usage

``` r
# S3 method for class 'adp_recurrent'
predict(object, data, type = c("prob", "class"), ...)
```

## Arguments

- object:

  A `adp_recurrent` object.

- data:

  Batch of features.

- type:

  `"prob"` (default): class probabilities. `"class"`: logical vector
  with the positive-class decision, using the threshold of the concept
  that answers.

- ...:

  Not used.

## Value

Predictions with the attributes `concept_uid` (concept that answered)
and `check_ratio` (its PSI/limit ratio when chosen by the check, `NA`
otherwise).
