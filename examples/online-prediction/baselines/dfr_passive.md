---
title: "dfr_passive Online Prediction Example"
output:
  html_document: 
    self_contained: true
---
# Passive Baseline Example

`dfr_passive()` is a dummy detector that reports a drift on every observation. Wrapped in `adp_retrain()`, it gives a model that discards its data and is retrained on every batch, which is a passive (blind) adaptation strategy.

## Learning goal

This example is the passive-adaptation baseline of the online prediction walkthroughs: compare its metrics with those of a real detector to see whether reacting only to detected drifts pays off.



``` r
# Load Heimdall and the built-in synthetic data stream.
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
df <- st_drift_examples$uv_vct_real_drift
```



``` r
# Plot the stream, coloured by the target.
plot(x=seq_len(nrow(df)), y=df$serie, col=df$target)
```

![plot of chunk unnamed-chunk-4](fig/dfr_passive/unnamed-chunk-4-1.png)


``` r
# Define features
features <- c('serie')

## Force Target as Factor
target <- 'target'
df[paste0(target)] <- factor(df[[target]])
slevels <- levels(df[[target]])

# Model threshold
th <- 0.5

# Simulation parameters
batch_size <- 50
warmup_size <- batch_size * 2
# Define the adp_retrain model
model <- adp_retrain(
  model=daltoolbox::cla_dtree(target, slevels), # Naive Bayes Classifier
  drift_method=dfr_passive(), # Reports a drift on every batch
  norm_class=nrm_memory(norm_class = daltoolbox::minmax()), # Normalization with MinMax
  warmup_size=warmup_size, # Warmup size used to train models
  incremental_memory=FALSE, # Do not force retrain in each batch
  class_balance='inactive', # No class balancing
  target_uni_drifter=FALSE, # Uses each features individually
  active_warmup = FALSE, # Only trains when warmup_size rows are available
  verbose=TRUE # Shows status messages
)
```



``` r
 # Simulation
sim <- daltoolbox::fit(stream_prediction(model, features=features, target=target, batch_size=batch_size, th=th), df)
```

```
## adp_retrain detected a drift, discarding old data
## adp_retrain detected a drift, discarding old data
## adp_retrain detected a drift, discarding old data
## adp_retrain detected a drift, discarding old data
```

``` r
results <- sim$results[, setdiff(names(sim$results), "elapsed")]
```



``` r
# Print the results of each batch and the batches where a drift was reported.
results
```

```
##    batch tp fp tn fn drifted accuracy precision   recall        f1
## 1      1  0  0  0  0   FALSE      NaN        NA       NA        NA
## 2      2  0  0  0  0   FALSE      NaN        NA       NA        NA
## 3      3 33  0 17  0    TRUE     1.00         1 1.000000 1.0000000
## 4      4  0  0  0  0   FALSE      NaN        NA       NA        NA
## 5      5 27  0 23  0    TRUE     1.00         1 1.000000 1.0000000
## 6      6  0  0  0  0   FALSE      NaN        NA       NA        NA
## 7      7 26  0 23  1    TRUE     0.98         1 0.962963 0.9811321
## 8      8  0  0  0  0   FALSE      NaN        NA       NA        NA
## 9      9 19  0 31  0    TRUE     1.00         1 1.000000 1.0000000
## 10    10  0  0  0  0   FALSE      NaN        NA       NA        NA
```


``` r
# Calculate metrics
print(paste('Precision', sim$summary$precision, 'Recall', sim$summary$recall, 'F1', sim$summary$f1, 'Accuracy', sim$summary$accuracy))
```

```
## [1] "Precision 1 Recall 0.990566037735849 F1 0.995260663507109 Accuracy 0.995"
```

``` r
plot(x=seq_len(nrow(df)), y=df$serie, col=as.numeric(df[[target]]))
abline(v=250, col='blue', lty=2)
for (drift_index in sim$drifts) {
  abline(v=drift_index*batch_size, col='red', lty=2)
}
```

![plot of chunk unnamed-chunk-9](fig/dfr_passive/unnamed-chunk-9-1.png)
