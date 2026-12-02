---
title: "dfr_cosine Online Prediction Example"
output:
  html_document:
    self_contained: true
---
# Cosine Similarity Online Prediction Example

`dfr_cosine()` monitors multivariate feature vectors by comparing the window cosine similarity against a baseline reference. In this online prediction workflow, `dfr_cosine()` is plugged into `adp_retrain()` to monitor **virtual concept drift (multivariate)** and retrain the classifier whenever a drift is reported.

Reference: Nigenda, D., et al. (2022). *Amazon SageMaker Model Monitor*. ACM SIGKDD. <doi:10.1145/3534678.3539145>

## Learning goal

This example shows how to plug `dfr_cosine()` into `adp_retrain()` for adaptive online classification:

1. load the built-in stream `st_drift_examples$mv_vct_real_drift`;
2. split the stream into sequential batches;
3. wrap a decision tree classifier and `dfr_cosine()` inside `adp_retrain()`;
4. evaluate prequential classification metrics and visualize the batches where drift triggered retraining.


``` r
# Load daltoolbox and Heimdall.
library(daltoolbox)
```

```
## 
## Attaching package: 'daltoolbox'
```

```
## The following object is masked from 'package:base':
## 
##     transform
```

``` r
library(heimdall)
```


``` r
# Fix the seed for reproducibility.
set.seed(1)
```


``` r
# Load the built-in synthetic stream.
data(st_drift_examples)
df <- st_drift_examples$mv_vct_real_drift
features <- c('serie1', 'serie2')
target <- "target"
df[[target]] <- factor(df[[target]])
slevels <- levels(df[[target]])
```


``` r
# Partition the stream into sequential batches of 50 observations.
batch_size <- 50

model <- adp_retrain(
  model = daltoolbox::cla_dtree(target, slevels),
  drift_method = dfr_cosine(n_reference = 100, window_size = 25, threshold = 0.8),
  norm_class = nrm_memory(norm_class = daltoolbox::minmax()),
  warmup_size = batch_size * 2,
  incremental_memory = FALSE,
  class_balance = "inactive",
  target_uni_drifter = FALSE,
  active_warmup = FALSE,
  verbose = TRUE
)
```


``` r
# Run the prequential batch loop (fit on previous batch, predict on current batch).
th <- 0.5
sim <- daltoolbox::fit(stream_prediction(model, features=features, target=target, batch_size=batch_size, th=th), df)
results <- sim$results[, setdiff(names(sim$results), "elapsed")]
print(results)
```

```
##    batch tp fp tn fn drifted accuracy precision    recall        f1
## 1      1  0  0  0  0   FALSE      NaN        NA        NA        NA
## 2      2  0  0  0  0   FALSE      NaN        NA        NA        NA
## 3      3 20  0 26  4   FALSE     0.92 1.0000000 0.8333333 0.9090909
## 4      4 20  0 29  1   FALSE     0.98 1.0000000 0.9523810 0.9756098
## 5      5 20  3 23  4   FALSE     0.86 0.8695652 0.8333333 0.8510638
## 6      6 31 19  0  0   FALSE     0.62 0.6200000 1.0000000 0.7654321
## 7      7 18 32  0  0   FALSE     0.36 0.3600000 1.0000000 0.5294118
## 8      8 21 29  0  0   FALSE     0.42 0.4200000 1.0000000 0.5915493
## 9      9 29 21  0  0   FALSE     0.58 0.5800000 1.0000000 0.7341772
## 10    10 24 26  0  0   FALSE     0.48 0.4800000 1.0000000 0.6486486
```


``` r
# Compute overall online classification metrics.
print(sprintf("Precision=%.3f Recall=%.3f F1=%.3f Accuracy=%.3f", sim$summary$precision, sim$summary$recall, sim$summary$f1, sim$summary$accuracy))
```

```
## [1] "Precision=0.585 Recall=0.953 F1=0.725 Accuracy=0.652"
```


``` r
# Plot the stream and mark the batches where drift triggered retraining.
plot(seq_len(nrow(df)), df[["serie1"]], col = as.numeric(df[[target]]),
     xlab = "Observation", ylab = "serie1", main = "dfr_cosine online prediction")
abline(v = 250, col = "blue", lty = 2)
```

![plot of chunk unnamed-chunk-7](fig/dfr_cosine/unnamed-chunk-7-1.png)

``` r
for (b in sim$drifts) {
  abline(v = b * batch_size, col = "red", lty = 2)
}
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 15:54:41.394338"
```

