---
title: "dfr_aedd Online Prediction Example"
output:
  html_document: 
    self_contained: true
---
# AEDD Example

AEDD is an unsupervised multivariate detector based on autoencoder reconstruction error. The intuition is that if recent data become harder to reconstruct than historical data, the feature distribution may have changed.

In this example, AEDD is used on a multivariate stream, so the interpretation is **virtual concept drift**.

Reference: Kaminskyi, D., Li, B., and Muller, E. (2022). *Reconstruction-based unsupervised drift detection over multivariate streaming data*. IEEE ICDMW. <doi:10.1109/ICDMW58026.2022.00109>

## Learning goal

This example is a compact template for online prediction with distribution-based dispersion drift monitoring with Heimdall.



``` r
# Load Heimdall and the built-in synthetic data stream.
library(daltoolboxdp)
library(heimdall)
```



``` r
# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)
```



``` r
# Load the univariate stream and derive the binary monitored signal.
data(st_drift_examples)
df <- st_drift_examples$mv_vct_real_drift
```



``` r
# Plot the binary stream monitored by ADWIN.
plot(x=seq_len(nrow(df)), y=df$serie1, col=df$target)
```

```
## Warning in seq_len(nrow(df)): first element used of 'length.out' argument
```

```
## Error in `seq_len()`:
## ! argument must be coercible to non-negative integer
```


``` r
# Define features
features <- c('serie1', 'serie2')

## Force Target as Factor
target <- 'target'
df[paste0(target)] <- factor(df[[target]])
slevels <- levels(df[[target]])

# Objects used to aggregate explainability data
results <- c()
norm_df <- c()
drift_input_df <- c()
hist_proj <- c()
recent_proj <- c()

# Model threshold
th <- 0.5

# Define batches
batch_size <- 50
batch_index <- c()
for(c in (1:(as.integer(nrow(df)/batch_size)))){
  batch_index <- cbind(batch_index, as.vector(rep(c, batch_size)))
}
```

```
## Error in `1:(as.integer(nrow(df) / batch_size))`:
## ! argument of length 0
```

``` r
df <- head(df, length(as.vector(batch_index)))
df['batch_index'] <- as.vector(batch_index)
ordered_batches <- sort(unique(df$batch_index))
old_start_batch <- ordered_batches[1]
# Simulation parameters
warmup_size <- batch_size * 2 # 
monitoring_step <- batch_size # Process data in batch_size frequency
# Define the adp_retrain model
model <- adp_retrain(
  model=daltoolbox::cla_dtree(target, slevels), # Naive Bayes Classifier
  drift_method=dfr_aedd(
    encoding_size=1, ae_class=daltoolboxdp::autoenc_ed, criteria='psi', threshold=0.1, 
    monitoring_step=batch_size), # Using AEDD
  norm_class=nrm_memory(norm_class = daltoolbox::minmax()), # Normalization with MinMax
  warmup_size=warmup_size, # Warmup size used to train models
  incremental_memory=FALSE, # Do not force retrain in each batch
  class_balance='inactive', # No class balancing
  target_uni_drifter=FALSE, # Uses each features individually
  active_warmup = FALSE, # Only trains when warmup_size rows are available
  verbose=TRUE # Shows status messages
)
```

```
## Error in `adp_retrain()`:
## ! could not find function "adp_retrain"
```



``` r
 # Simulation
start_time <- Sys.time()
for (batch in ordered_batches[2:length(ordered_batches)]){
  start_batch_time <- Sys.time()
  
  print(paste0('Time Step:', batch))
  
  # Define batches
  new_batch <- df[df$batch_index == batch,]
  last_batch <- df[(df$batch_index < batch) & (df$batch_index >= old_start_batch),]
  old_start_batch <- batch
  
  # Define Training Data
  x_train <- last_batch[, features, drop=FALSE]
  y_train <- last_batch[, target, drop=FALSE]
  
  # Define Test Data
  x_test <- new_batch[, features, drop=FALSE]
  y_test <- new_batch[, target]
  
  model <- daltoolbox::fit(model, x_train, y_train)
  
  # If there is a model, predict and calculate metrics
  if(model$fitted){
    test_predictions <- predict(model, x_test)
    # If only one class
    if(length(names(test_predictions)) == 1){
      if('TRUE' %in% names(test_predictions)){
        y_pred <- factor(test_predictions[, 1] >= th)
      }else if('FALSE' %in% names(test_predictions)){
        y_pred <- factor(test_predictions[, 1] < th)
      }
    # If two classes
    }else{
      y_pred <- factor(test_predictions[, 2] >= th)
    }
    
    levels(y_pred) <- slevels
    
    # Metrics calculation
    y_pred <- as.numeric(y_pred)
    y_test <- as.numeric(y_test)

    true_positives <- sum((y_pred == 2) & (y_test == 2))
    false_positives <- sum((y_pred == 2) & (y_test == 1))
    true_negatives <- sum((y_pred == 1) & (y_test == 1))
    false_negatives <- sum((y_pred == 1) & (y_test == 2))
  }else{
    true_positives <- 0
    false_positives <- 0
    true_negatives <- 0
    false_negatives <- 0
  }
  
  elap_batch_time <- Sys.time() - start_batch_time
  
  # Aggregate results
  results <- rbind(results, 
                   c(
                     batch,
                     true_positives,
                     false_positives,
                     true_negatives,
                     false_negatives,
                     model$drifted,
                     elap_batch_time
                   )
  )
  
}
results<- as.data.frame(results)
names(results) <- c('Batch Index', 'tp', 'fp', 'tn', 'fn', 'drifted', 'elap')
```

```
## Error in `names(results) <- c("Batch Index", "tp", "fp", "tn", "fn", "drifted", "elap")`:
## ! 'names' attribute [7] must be the same length as the vector [0]
```



``` r
# Print the positions where DDM detected drift.
results
```

```
## data frame with 0 columns and 0 rows
```


``` r
# Calculate metrics
beta <- 1
tp_sum <- sum(results['tp'])
```

```
## Error in `[.data.frame`:
## ! undefined columns selected
```

``` r
fp_sum <- sum(results['fp'])
```

```
## Error in `[.data.frame`:
## ! undefined columns selected
```

``` r
tn_sum <- sum(results['tn'])
```

```
## Error in `[.data.frame`:
## ! undefined columns selected
```

``` r
fn_sum <- sum(results['fn'])
```

```
## Error in `[.data.frame`:
## ! undefined columns selected
```

``` r
precision <- tp_sum/(tp_sum + fp_sum)
```

```
## Error:
## ! object 'tp_sum' not found
```

``` r
recall <- tp_sum/(tp_sum + fn_sum)
```

```
## Error:
## ! object 'tp_sum' not found
```

``` r
accuracy <- (tp_sum + tn_sum)/(tp_sum + fp_sum + tn_sum + fn_sum)
```

```
## Error:
## ! object 'tp_sum' not found
```

``` r
f1 <- (1 + beta^2) * (precision * recall) / (((beta^2)*precision) + recall)
```

```
## Error:
## ! object 'precision' not found
```

``` r
print(paste('Precision', precision, 'Recall', recall, 'F1', f1, 'Accuracy', accuracy))
```

```
## Error:
## ! object 'precision' not found
```

``` r
plot(x=seq_len(nrow(df)), y=df$serie1, col=as.numeric(df[[target]]))
```

```
## Warning in seq_len(nrow(df)): first element used of 'length.out' argument
```

```
## Error in `seq_len()`:
## ! argument must be coercible to non-negative integer
```

``` r
abline(v=250, col='blue', lty=2)
```

```
## Error in `int_abline()`:
## ! plot.new has not been called yet
```

``` r
for (drift_index in results[results['drifted'] == 1, 'Batch Index']) {
  abline(v=drift_index*batch_size, col='red', lty=2)
}
```

```
## Error in `[.data.frame`:
## ! undefined columns selected
```
