# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Load the built-in synthetic stream.
data(st_drift_examples)
df <- st_drift_examples$mv_vct_real_drift
features <- c('serie1', 'serie2')
target <- "target"
df[[target]] <- factor(df[[target]])
slevels <- levels(df[[target]])

# Partition the stream into sequential batches of 50 observations.
batch_size <- 50
n_batches <- as.integer(nrow(df) / batch_size)
df <- head(df, n_batches * batch_size)
df$batch_index <- rep(seq_len(n_batches), each = batch_size)
ordered_batches <- sort(unique(df$batch_index))

model <- adp_retrain(
  model = daltoolbox::cla_dtree(target, slevels),
  drift_method = dfr_padd(chunk_size = 50, outputs = 10, replications = 10, sample_size = 25, alpha = 0.05, threshold = 0.17, seed = 1),
  norm_class = nrm_memory(norm_class = daltoolbox::minmax()),
  warmup_size = batch_size * 2,
  incremental_memory = FALSE,
  class_balance = "inactive",
  target_uni_drifter = FALSE,
  active_warmup = FALSE,
  verbose = TRUE
)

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

# Plot the stream and mark the batches where drift triggered retraining.
plot(seq_len(nrow(df)), df[["serie1"]], col = as.numeric(df[[target]]),
     xlab = "Observation", ylab = "serie1", main = "dfr_padd online prediction")
abline(v = 250, col = "blue", lty = 2)
for (b in results$batch[results$drifted == 1]) {
  abline(v = b * batch_size, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
