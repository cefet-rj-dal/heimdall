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

![plot of chunk unnamed-chunk-4](fig/dfr_aedd/unnamed-chunk-4-1.png)


``` r
# Define features
features <- c('serie1', 'serie2')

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



``` r
 # Simulation
sim <- daltoolbox::fit(stream_prediction(model, features=features, target=target, batch_size=batch_size, th=th), df)
```

```
## Warning: dfr_aedd: values outside [0, 1] were clipped. Normalize the data
## (e.g., with daltoolbox::minmax()) before feeding the detector.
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
## 3      3 20  0 26  4   FALSE     0.92 1.0000000 0.8333333 0.9090909
## 4      4 20  0 29  1   FALSE     0.98 1.0000000 0.9523810 0.9756098
## 5      5 20  3 23  4   FALSE     0.86 0.8695652 0.8333333 0.8510638
## 6      6 31 19  0  0    TRUE     0.62 0.6200000 1.0000000 0.7654321
## 7      7  0  0  0  0   FALSE      NaN        NA        NA        NA
## 8      8 18  4 25  3   FALSE     0.86 0.8181818 0.8571429 0.8372093
## 9      9 21  4 17  8   FALSE     0.76 0.8400000 0.7241379 0.7777778
## 10    10 20  1 25  4   FALSE     0.90 0.9523810 0.8333333 0.8888889
```


``` r
# Calculate metrics
print(paste('Precision', sim$summary$precision, 'Recall', sim$summary$recall, 'F1', sim$summary$f1, 'Accuracy', sim$summary$accuracy))
```

```
## [1] "Precision 0.828729281767956 Recall 0.862068965517241 F1 0.845070422535211 Accuracy 0.842857142857143"
```

``` r
plot(x=seq_len(nrow(df)), y=df$serie1, col=as.numeric(df[[target]]))
abline(v=250, col='blue', lty=2)
for (drift_index in sim$drifts) {
  abline(v=drift_index*batch_size, col='red', lty=2)
}
```

![plot of chunk unnamed-chunk-9](fig/dfr_aedd/unnamed-chunk-9-1.png)
