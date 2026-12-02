---
title: "dfr_multi_criteria Online Prediction Example"
output:
  html_document: 
    self_contained: true
---
# Multi-Criteria Example

`dfr_multi_criteria()` combines several distribution-based detectors into a single decision. Here it combines Page-Hinkley, which reacts to shifts of the mean, with KSWIN, which reacts to any change of the distribution, and reports a drift as soon as either of them does (`combination = "or"`).

In this example, the combined detectors monitor the input feature, so the interpretation is **virtual concept drift**.

## Learning goal

This example is a compact template for online prediction with several distribution-based detectors combined into a single decision.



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

![plot of chunk unnamed-chunk-4](fig/dfr_multi_criteria/unnamed-chunk-4-1.png)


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
  drift_method=dfr_multi_criteria(list(ph=dfr_page_hinkley(target_feat='serie'), kswin=dfr_kswin(target_feat='serie', window_size=100, stat_size=50, alpha=0.0001)), combination='or'), # Using Page-Hinkley or KSWIN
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
# Calculate metrics
print(paste('Precision', sim$summary$precision, 'Recall', sim$summary$recall, 'F1', sim$summary$f1, 'Accuracy', sim$summary$accuracy))
```

```
## [1] "Precision 0.993548387096774 Recall 0.846153846153846 F1 0.913946587537092 Accuracy 0.917142857142857"
```

``` r
plot(x=seq_len(nrow(df)), y=df$serie, col=as.numeric(df[[target]]))
abline(v=250, col='blue', lty=2)
for (drift_index in sim$drifts) {
  abline(v=drift_index*batch_size, col='red', lty=2)
}
```

![plot of chunk unnamed-chunk-9](fig/dfr_multi_criteria/unnamed-chunk-9-1.png)
