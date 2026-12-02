# Metrics from a confusion matrix

Metrics of a batch from the counts of its confusion matrix, vectorised
over batches. A metric whose denominator is zero comes back as `NA`.

## Usage

``` r
cm_metrics(TP, FP, TN, FN)
```

## Arguments

- TP:

  True positives, one value per batch.

- FP:

  False positives, one value per batch.

- TN:

  True negatives, one value per batch.

- FN:

  False negatives, one value per batch.

## Value

A list with `accuracy`, `precision`, `recall` and `f1`, one value per
batch.

## Examples

``` r
cm_metrics(TP = 8, FP = 2, TN = 85, FN = 5)
#> $accuracy
#> [1] 0.93
#> 
#> $precision
#> [1] 0.8
#> 
#> $recall
#> [1] 0.6153846
#> 
#> $f1
#> [1] 0.6956522
#> 
```
