---
title: "dfr_psi Online Prediction Example"
output:
  html_document:
    self_contained: true
---
# Population Stability Index (PSI) Online Prediction Example

`dfr_psi()` monitors the Population Stability Index per feature over quantile bins of a baseline reference window. In this online prediction workflow, `dfr_psi()` is plugged into `adp_retrain()` to monitor **virtual concept drift (multivariate)** and retrain the classifier whenever a drift is reported.

Reference: Kurian, F., and Allali, J. (2024). *Population Stability Index for monitoring model inputs*. Journal of Data, Information and Management.

## Learning goal

This example shows how to plug `dfr_psi()` into `adp_retrain()` for adaptive online classification:

1. load the built-in stream `st_drift_examples$mv_vct_real_drift`;
2. split the stream into sequential batches;
3. wrap a decision tree classifier and `dfr_psi()` inside `adp_retrain()`;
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
  drift_method = dfr_psi(n_reference = 100, window_size = 50, bins = 5, threshold = 0.1),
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
## 5      5 20  3 23  4    TRUE     0.86 0.8695652 0.8333333 0.8510638
## 6      6  0  0  0  0   FALSE      NaN        NA        NA        NA
## 7      7 15  3 29  3   FALSE     0.88 0.8333333 0.8333333 0.8333333
## 8      8 18  2 27  3   FALSE     0.90 0.9000000 0.8571429 0.8780488
## 9      9 24  0 21  5    TRUE     0.90 1.0000000 0.8275862 0.9056604
## 10    10  0  0  0  0   FALSE      NaN        NA        NA        NA
```


``` r
# Compute overall online classification metrics.
print(sprintf("Precision=%.3f Recall=%.3f F1=%.3f Accuracy=%.3f", sim$summary$precision, sim$summary$recall, sim$summary$f1, sim$summary$accuracy))
```

```
## [1] "Precision=0.936 Recall=0.854 F1=0.893 Accuracy=0.907"
```


``` r
# Plot the stream and mark the batches where drift triggered retraining.
plot(seq_len(nrow(df)), df[["serie1"]], col = as.numeric(df[[target]]),
     xlab = "Observation", ylab = "serie1", main = "dfr_psi online prediction")
abline(v = 250, col = "blue", lty = 2)
for (b in sim$drifts) {
  abline(v = b * batch_size, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-7](fig/dfr_psi/unnamed-chunk-7-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 15:54:57.226315"
```

