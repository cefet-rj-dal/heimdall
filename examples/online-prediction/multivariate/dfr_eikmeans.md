---
title: "dfr_eikmeans Online Prediction Example"
output:
  html_document:
    self_contained: true
---
# EI-kMeans Online Prediction Example

`dfr_eikmeans()` partitions the feature space with equal-intensity k-means clusters and applies a chi-square test to incoming windows. In this online prediction workflow, `dfr_eikmeans()` is plugged into `adp_retrain()` to monitor **virtual concept drift (multivariate)** and retrain the classifier whenever a drift is reported.

Reference: Liu, A., Lu, J., and Zhang, G. (2021). *Concept drift detection via equal intensity k-means space partitioning*. IEEE Trans. Cybernetics, 51(6), 3198-3211. <doi:10.1109/TCYB.2020.2983962>

## Learning goal

This example shows how to plug `dfr_eikmeans()` into `adp_retrain()` for adaptive online classification:

1. load the built-in stream `st_drift_examples$mv_vct_real_drift`;
2. split the stream into sequential batches;
3. wrap a decision tree classifier and `dfr_eikmeans()` inside `adp_retrain()`;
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
  drift_method = dfr_eikmeans(n_train = 150, window_size = 50, k = 6, min_points = 10),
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
## 6      6 31 19  0  0    TRUE     0.62 0.6200000 1.0000000 0.7654321
## 7      7  0  0  0  0   FALSE      NaN        NA        NA        NA
## 8      8 18  4 25  3   FALSE     0.86 0.8181818 0.8571429 0.8372093
## 9      9 21  4 17  8   FALSE     0.76 0.8400000 0.7241379 0.7777778
## 10    10 20  1 25  4   FALSE     0.90 0.9523810 0.8333333 0.8888889
```


``` r
# Compute overall online classification metrics.
print(sprintf("Precision=%.3f Recall=%.3f F1=%.3f Accuracy=%.3f", sim$summary$precision, sim$summary$recall, sim$summary$f1, sim$summary$accuracy))
```

```
## [1] "Precision=0.829 Recall=0.862 F1=0.845 Accuracy=0.843"
```


``` r
# Plot the stream and mark the batches where drift triggered retraining.
plot(seq_len(nrow(df)), df[["serie1"]], col = as.numeric(df[[target]]),
     xlab = "Observation", ylab = "serie1", main = "dfr_eikmeans online prediction")
abline(v = 250, col = "blue", lty = 2)
for (b in sim$drifts) {
  abline(v = b * batch_size, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-7](fig/dfr_eikmeans/unnamed-chunk-7-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 15:54:45.704977"
```

