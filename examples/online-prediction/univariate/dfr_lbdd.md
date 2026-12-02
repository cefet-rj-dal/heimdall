---
title: "dfr_lbdd Example"
output:
  html_document: 
    self_contained: true
---
# LBDD Example

LBDD compares the variability of historical and recent windows using Levene's test. It is useful when the most relevant change is not the average level of the signal, but its dispersion.

In this example, LBDD is used for **virtual concept drift** detection.

Reference: Giusti, L., Carvalho, L., Gomes, A. T., Coutinho, R., Soares, J., and Ogasawara, E. (2021). *Analysing flight delay under concept drift*. Evolving Systems. <doi:10.1007/s12530-021-09415-z>

## Learning goal

This example is a compact template for online prediction with distribution-based dispersion drift monitoring with Heimdall.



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
df <- st_drift_examples$uv_vdp_real_drift
```



``` r
# Plot the binary stream monitored by ADWIN.
plot(x=seq_len(nrow(df)), y=df$serie, col=df$target)
```

![plot of chunk unnamed-chunk-4](fig/dfr_lbdd/unnamed-chunk-4-1.png)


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
  drift_method=dfr_lbdd(target_feat='serie', alpha=0.05, window_size=100), # Using LBDD
  norm_class=nrm_memory(norm_class = daltoolbox::zscore()), # Normalization with Z-Score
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
# Print the positions where DDM detected drift.
results
```

```
##    batch tp fp tn fn drifted accuracy precision    recall        f1
## 1      1  0  0  0  0   FALSE      NaN        NA        NA        NA
## 2      2  0  0  0  0   FALSE      NaN        NA        NA        NA
## 3      3 17  0 33  0   FALSE     1.00 1.0000000 1.0000000 1.0000000
## 4      4 23  0 27  0   FALSE     1.00 1.0000000 1.0000000 1.0000000
## 5      5 23  1 26  0    TRUE     0.98 0.9583333 1.0000000 0.9787234
## 6      6  0  0  0  0   FALSE      NaN        NA        NA        NA
## 7      7 22  1 21  6   FALSE     0.86 0.9565217 0.7857143 0.8627451
## 8      8 23  3 16  8   FALSE     0.78 0.8846154 0.7419355 0.8070175
## 9      9 25  7 17  1   FALSE     0.84 0.7812500 0.9615385 0.8620690
## 10    10 22  2 21  5   FALSE     0.86 0.9166667 0.8148148 0.8627451
```


``` r
# Calculate metrics
print(paste('Precision', sim$summary$precision, 'Recall', sim$summary$recall, 'F1', sim$summary$f1, 'Accuracy', sim$summary$accuracy))
```

```
## [1] "Precision 0.917159763313609 Recall 0.885714285714286 F1 0.901162790697674 Accuracy 0.902857142857143"
```

``` r
plot(x=seq_len(nrow(df)), y=df$serie, col=as.numeric(df[[target]]))
abline(v=250, col='blue', lty=2)
for (drift_index in sim$drifts) {
  abline(v=drift_index*batch_size, col='red', lty=2)
}
```

![plot of chunk unnamed-chunk-9](fig/dfr_lbdd/unnamed-chunk-9-1.png)
