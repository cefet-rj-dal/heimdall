---
title: "dfr_greedyks Online Prediction Example"
output:
  html_document:
    self_contained: true
---
# GreedyKS Online Prediction Example

`dfr_greedyks()` monitors the univariate feature stream with an online one-sample Kolmogorov-Smirnov test backed by a constant-memory sketch. In this online prediction workflow, `dfr_greedyks()` is plugged into `adp_retrain()` to monitor **virtual concept drift (univariate)** and retrain the classifier whenever a drift is reported.

Reference: Cardoso, D. O., and Galeno, R. (2023). *GreedyKS: Online Kolmogorov-Smirnov test with constant memory*. Journal of Computational Science, 71, 102057. <doi:10.1016/j.jocs.2023.102057>

## Learning goal

This example shows how to plug `dfr_greedyks()` into `adp_retrain()` for adaptive online classification:

1. load the built-in stream `st_drift_examples$uv_vct_real_drift`;
2. split the stream into sequential batches;
3. wrap a decision tree classifier and `dfr_greedyks()` inside `adp_retrain()`;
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
```

```
## Error in `head.default()`:
## ! invalid 'n' - must contain at least one non-missing element, got none.
```

``` r
df$batch_index <- rep(seq_len(n_batches), each = batch_size)
```

```
## Warning in seq_len(n_batches): first element used of 'length.out' argument
```

```
## Error in `seq_len()`:
## ! argument must be coercible to non-negative integer
```

``` r
ordered_batches <- sort(unique(df$batch_index))

model <- adp_retrain(
  model = daltoolbox::cla_dtree(target, slevels),
  drift_method = dfr_greedyks(cdf = 'norm', reference_size = 100, m = 50, alpha = 0.05, target_feat = 'serie'),
  norm_class = nrm_memory(norm_class = daltoolbox::minmax()),
  warmup_size = batch_size * 2,
  incremental_memory = FALSE,
  class_balance = "inactive",
  target_uni_drifter = FALSE,
  active_warmup = FALSE,
  verbose = TRUE
)
```

```
## Error in `adp_retrain()`:
## ! could not find function "adp_retrain"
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
print(results)
```

```
## NULL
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
## [1] "Precision=0.000 Recall=0.000 F1=0.000 Accuracy=0.000"
```


``` r
# Plot the stream and mark the batches where drift triggered retraining.
plot(seq_len(nrow(df)), df[["serie"]], col = as.numeric(df[[target]]),
     xlab = "Observation", ylab = "serie", main = "dfr_greedyks online prediction")
```

```
## Warning in seq_len(nrow(df)): first element used of 'length.out' argument
```

```
## Error in `seq_len()`:
## ! argument must be coercible to non-negative integer
```

``` r
abline(v = 250, col = "blue", lty = 2)
```

```
## Error in `int_abline()`:
## ! plot.new has not been called yet
```

``` r
for (b in results$batch[results$drifted == 1]) {
  abline(v = b * batch_size, col = "red", lty = 2)
}
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 08:54:32.572023"
```

