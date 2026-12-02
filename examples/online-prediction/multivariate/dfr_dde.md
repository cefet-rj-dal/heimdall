---
title: "dfr_dde Online Prediction Example"
output:
  html_document:
    self_contained: true
---
# Domino Drift Effect (DDE) Online Prediction Example

`dfr_dde()` monitors a subset of features and estimates drift probabilities on correlated unmonitored features. In this online prediction workflow, `dfr_dde()` is plugged into `adp_retrain()` to monitor **virtual concept drift (multivariate)** and retrain the classifier whenever a drift is reported.

Reference: Szűcs, G., and Németh, M. (2025). *Domino drift effect approach for probability estimation of feature drift in high-dimensional data*. KAIS, 67, 4597-4621. <doi:10.1007/s10115-025-02362-0>

## Learning goal

This example shows how to plug `dfr_dde()` into `adp_retrain()` for adaptive online classification:

1. load the built-in stream `st_drift_examples$mv_vct_real_drift`;
2. split the stream into sequential batches;
3. wrap a decision tree classifier and `dfr_dde()` inside `adp_retrain()`;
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
  drift_method = dfr_dde(monitored = 'serie1', test = 'ks', threshold = 0.05, window_size = 100, monitoring_step = 25),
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
```

```
## adp_retrain detected a drift, discarding old data
```

``` r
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
## 7      7 18 32  0  0    TRUE     0.36 0.3600000 1.0000000 0.5294118
## 8      8  0  0  0  0   FALSE      NaN        NA        NA        NA
## 9      9 26  0 21  3   FALSE     0.94 1.0000000 0.8965517 0.9454545
## 10    10 23  0 26  1   FALSE     0.98 1.0000000 0.9583333 0.9787234
```


``` r
# Compute overall online classification metrics.
print(sprintf("Precision=%.3f Recall=%.3f F1=%.3f Accuracy=%.3f", sim$summary$precision, sim$summary$recall, sim$summary$f1, sim$summary$accuracy))
```

```
## [1] "Precision=0.745 Recall=0.924 F1=0.825 Accuracy=0.809"
```


``` r
# Plot the stream and mark the batches where drift triggered retraining.
plot(seq_len(nrow(df)), df[["serie1"]], col = as.numeric(df[[target]]),
     xlab = "Observation", ylab = "serie1", main = "dfr_dde online prediction")
abline(v = 250, col = "blue", lty = 2)
for (b in sim$drifts) {
  abline(v = b * batch_size, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-7](fig/dfr_dde/unnamed-chunk-7-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 15:54:43.678806"
```

