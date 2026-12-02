---
title: "dfr_onlinebcp Online Prediction Example"
output:
  html_document:
    self_contained: true
---
# onlineBcp Online Prediction Example

`dfr_onlinebcp()` maintains the online Bayesian posterior of the last change point on the monitored feature stream. In this online prediction workflow, `dfr_onlinebcp()` is plugged into `adp_retrain()` to monitor **virtual concept drift (univariate)** and retrain the classifier whenever a drift is reported.

Reference: Xu, J., Yigiter, A., and Chen, J. (2022). *onlineBcp: An R package for online Bayesian change point detection*. SoftwareX, 18, 101040. <doi:10.1016/j.softx.2022.101040>

## Learning goal

This example shows how to plug `dfr_onlinebcp()` into `adp_retrain()` for adaptive online classification:

1. load the built-in stream `st_drift_examples$uv_vct_real_drift`;
2. split the stream into sequential batches;
3. wrap a decision tree classifier and `dfr_onlinebcp()` inside `adp_retrain()`;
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
df <- st_drift_examples$uv_vct_real_drift
features <- c('serie')
target <- "target"
df[[target]] <- factor(df[[target]])
slevels <- levels(df[[target]])
```


``` r
# Partition the stream into sequential batches of 50 observations.
batch_size <- 50

model <- adp_retrain(
  model = daltoolbox::cla_dtree(target, slevels),
  drift_method = dfr_onlinebcp(target_feat = 'serie', theta = 0.95, threshold = 0.5),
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
##    batch tp fp tn fn drifted accuracy precision   recall        f1
## 1      1  0  0  0  0   FALSE      NaN        NA       NA        NA
## 2      2  0  0  0  0   FALSE      NaN        NA       NA        NA
## 3      3 33  0 17  0   FALSE     1.00         1 1.000000 1.0000000
## 4      4 27  0 23  0   FALSE     1.00         1 1.000000 1.0000000
## 5      5 26  0 23  1   FALSE     0.98         1 0.962963 0.9811321
## 6      6  0  0 23 27   FALSE     0.46        NA 0.000000        NA
## 7      7  0  0 23 27   FALSE     0.46        NA 0.000000        NA
## 8      8  0  0 26 24   FALSE     0.52        NA 0.000000        NA
## 9      9  0  0 31 19   FALSE     0.62        NA 0.000000        NA
## 10    10  0  0 25 25   FALSE     0.50        NA 0.000000        NA
```


``` r
# Compute overall online classification metrics.
print(sprintf("Precision=%.3f Recall=%.3f F1=%.3f Accuracy=%.3f", sim$summary$precision, sim$summary$recall, sim$summary$f1, sim$summary$accuracy))
```

```
## [1] "Precision=1.000 Recall=0.411 F1=0.583 Accuracy=0.692"
```


``` r
# Plot the stream and mark the batches where drift triggered retraining.
plot(seq_len(nrow(df)), df[["serie"]], col = as.numeric(df[[target]]),
     xlab = "Observation", ylab = "serie", main = "dfr_onlinebcp online prediction")
abline(v = 250, col = "blue", lty = 2)
```

![plot of chunk unnamed-chunk-7](fig/dfr_onlinebcp/unnamed-chunk-7-1.png)

``` r
for (b in sim$drifts) {
  abline(v = b * batch_size, col = "red", lty = 2)
}
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 15:56:20.398911"
```

