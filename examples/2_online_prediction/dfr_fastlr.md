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
## Anexando pacote: 'daltoolbox'
```

```
## O seguinte objeto é mascarado por 'package:base':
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
n_batches <- as.integer(nrow(df) / batch_size)
df <- head(df, n_batches * batch_size)
df$batch_index <- rep(seq_len(n_batches), each = batch_size)
ordered_batches <- sort(unique(df$batch_index))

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
results <- NULL
for (batch in ordered_batches[-1]) {
  new_batch <- df[df$batch_index == batch, ]
  last_batch <- df[df$batch_index == (batch - 1), ]

  x_train <- last_batch[, features, drop = FALSE]
  y_train <- last_batch[, target, drop = FALSE]
  x_test <- new_batch[, features, drop = FALSE]
  y_test <- new_batch[, target]

  model <- daltoolbox::fit(model, x_train, y_train)

  if (model$fitted) {
    preds <- predict(model, x_test)
    if (ncol(preds) == 1) {
      y_pred <- factor(if ("TRUE" %in% colnames(preds)) preds[, 1] >= th else preds[, 1] < th)
    } else {
      y_pred <- factor(preds[, 2] >= th)
    }
    levels(y_pred) <- slevels
    yp <- as.numeric(y_pred)
    yt <- as.numeric(y_test)
    tp <- sum(yp == 2 & yt == 2)
    fp <- sum(yp == 2 & yt == 1)
    tn <- sum(yp == 1 & yt == 1)
    fn <- sum(yp == 1 & yt == 2)
  } else {
    tp <- fp <- tn <- fn <- 0
  }

  results <- rbind(results, data.frame(
    batch = batch, tp = tp, fp = fp, tn = tn, fn = fn, drifted = as.integer(model$drifted)
  ))
}
```

```
## adp_retrain detected a drift, discarding old data
```

``` r
print(results)
```

```
##   batch tp fp tn fn drifted
## 1     2  0  0  0  0       0
## 2     3 33  0 17  0       0
## 3     4 27  0 23  0       0
## 4     5 26  0 23  1       0
## 5     6  0  0 23 27       0
## 6     7  0  0  0  0       1
## 7     8 24  1 25  0       0
## 8     9 19  0 31  0       0
## 9    10 25  0 25  0       0
```


``` r
# Compute overall online classification metrics.
tp_sum <- sum(results$tp)
fp_sum <- sum(results$fp)
tn_sum <- sum(results$tn)
fn_sum <- sum(results$fn)
precision <- tp_sum / max(1, tp_sum + fp_sum)
recall <- tp_sum / max(1, tp_sum + fn_sum)
accuracy <- (tp_sum + tn_sum) / max(1, tp_sum + fp_sum + tn_sum + fn_sum)
f1 <- if ((precision + recall) > 0) 2 * precision * recall / (precision + recall) else 0
print(sprintf("Precision=%.3f Recall=%.3f F1=%.3f Accuracy=%.3f", precision, recall, f1, accuracy))
```

```
## [1] "Precision=0.994 Recall=0.846 F1=0.914 Accuracy=0.917"
```


``` r
# Plot the stream and mark the batches where drift triggered retraining.
plot(seq_len(nrow(df)), df[["serie"]], col = as.numeric(df[[target]]),
     xlab = "Observation", ylab = "serie", main = "dfr_fastlr online prediction")
abline(v = 250, col = "blue", lty = 2)
for (b in results$batch[results$drifted == 1]) {
  abline(v = b * batch_size, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-7](fig/dfr_fastlr/unnamed-chunk-7-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-01 15:43:59.085346"
```

