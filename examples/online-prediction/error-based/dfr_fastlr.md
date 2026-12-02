---
title: "dfr_fastlr Online Prediction Example"
output:
  html_document:
    self_contained: true
---
# FastLR Online Prediction Example

`dfr_fastlr()` monitors the binary error stream of the classifier using the best two-segment Bernoulli likelihood-ratio split over border indices. In this online prediction workflow, `dfr_fastlr()` is plugged into `adp_retrain()` to monitor **real concept drift (error-based)** and retrain the classifier whenever a drift is reported.

Reference: Tatti, N. (2019). *Fast Algorithm for Finding the Best Change Point in Binary Streams*. ECML PKDD. <doi:10.1007/978-3-030-10925-7_38>

## Learning goal

This example shows how to plug `dfr_fastlr()` into `adp_retrain()` for adaptive online classification:

1. load the built-in stream `st_drift_examples$uv_vct_real_drift`;
2. split the stream into sequential batches;
3. wrap a decision tree classifier and `dfr_fastlr()` inside `adp_retrain()`;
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
  drift_method = dfr_fastlr(tau = 4, eps = 0.1),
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
##    batch tp fp tn fn drifted accuracy precision   recall        f1
## 1      1  0  0  0  0   FALSE      NaN        NA       NA        NA
## 2      2  0  0  0  0   FALSE      NaN        NA       NA        NA
## 3      3 33  0 17  0   FALSE     1.00      1.00 1.000000 1.0000000
## 4      4 27  0 23  0   FALSE     1.00      1.00 1.000000 1.0000000
## 5      5 26  0 23  1   FALSE     0.98      1.00 0.962963 0.9811321
## 6      6  0  0 23 27    TRUE     0.46        NA 0.000000        NA
## 7      7  0  0  0  0   FALSE      NaN        NA       NA        NA
## 8      8 24  1 25  0   FALSE     0.98      0.96 1.000000 0.9795918
## 9      9 19  0 31  0   FALSE     1.00      1.00 1.000000 1.0000000
## 10    10 25  0 25  0   FALSE     1.00      1.00 1.000000 1.0000000
```


``` r
# Compute overall online classification metrics.
print(sprintf("Precision=%.3f Recall=%.3f F1=%.3f Accuracy=%.3f", sim$summary$precision, sim$summary$recall, sim$summary$f1, sim$summary$accuracy))
```

```
## [1] "Precision=0.994 Recall=0.846 F1=0.914 Accuracy=0.917"
```


``` r
# Plot the stream and mark the batches where drift triggered retraining.
plot(seq_len(nrow(df)), df[["serie"]], col = as.numeric(df[[target]]),
     xlab = "Observation", ylab = "serie", main = "dfr_fastlr online prediction")
abline(v = 250, col = "blue", lty = 2)
for (b in sim$drifts) {
  abline(v = b * batch_size, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-7](fig/dfr_fastlr/unnamed-chunk-7-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 15:54:36.718557"
```

