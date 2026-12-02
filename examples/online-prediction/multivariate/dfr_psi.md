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
n_batches <- as.integer(nrow(df) / batch_size)
df <- head(df, n_batches * batch_size)
df$batch_index <- rep(seq_len(n_batches), each = batch_size)
ordered_batches <- sort(unique(df$batch_index))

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
## adp_retrain detected a drift, discarding old data
```

``` r
print(results)
```

```
##   batch tp fp tn fn drifted
## 1     2  0  0  0  0       0
## 2     3 20  0 26  4       0
## 3     4 20  0 29  1       0
## 4     5 20  3 23  4       0
## 5     6  0  0  0  0       1
## 6     7 15  3 29  3       0
## 7     8 18  2 27  3       0
## 8     9 24  0 21  5       0
## 9    10  0  0  0  0       1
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
## [1] "Precision=0.936 Recall=0.854 F1=0.893 Accuracy=0.907"
```


``` r
# Plot the stream and mark the batches where drift triggered retraining.
plot(seq_len(nrow(df)), df[["serie1"]], col = as.numeric(df[[target]]),
     xlab = "Observation", ylab = "serie1", main = "dfr_psi online prediction")
abline(v = 250, col = "blue", lty = 2)
for (b in results$batch[results$drifted == 1]) {
  abline(v = b * batch_size, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-7](fig/dfr_psi/unnamed-chunk-7-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 13:28:50.597833"
```

