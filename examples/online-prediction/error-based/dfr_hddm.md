---
title: "dfr_hddm Online Prediction Example"
output:
  html_document: 
    self_contained: true
---
# HDDM Example

HDDM_A uses Hoeffding bounds to test whether the mean of the monitored error stream has increased more than expected under stationarity. In practice, this makes it a detector for **real concept drift**.

Reference: Frias-Blanco, I., del Campo-Avila, J., Ramos-Jimenez, G., Morales-Bueno, R., Ortiz-Diaz, A., and Caballero-Mota, Y. (2015). *Online and nonparametric drift detection methods based on Hoeffding's bounds*. IEEE Transactions on Knowledge and Data Engineering, 27(3), 810-823. <doi:10.1109/TKDE.2014.2345382>

## Learning goal

This example is a compact template for online prediction with error-based drift monitoring with Heimdall.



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
df <- st_drift_examples$mv_real_drift
```



``` r
# Plot the binary stream monitored by DDM.
plot(x=seq_len(nrow(df)), y=df$serie1)
```

![plot of chunk unnamed-chunk-4](fig/dfr_hddm/unnamed-chunk-4-1.png)

``` r
plot(x=seq_len(nrow(df)), y=df$serie2)
```

![plot of chunk unnamed-chunk-4](fig/dfr_hddm/unnamed-chunk-4-2.png)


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
  drift_method=dfr_hddm(drift_confidence=0.01), # Using HDDM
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
# Print the positions where DDM detected drift.
results
```

```
##    batch tp fp tn fn drifted accuracy precision     recall         f1
## 1      1  0  0  0  0   FALSE      NaN        NA         NA         NA
## 2      2  0  0  0  0   FALSE      NaN        NA         NA         NA
## 3      3 20  0 26  4   FALSE     0.92 1.0000000 0.83333333 0.90909091
## 4      4 20  0 29  1   FALSE     0.98 1.0000000 0.95238095 0.97560976
## 5      5 20  3 23  4   FALSE     0.86 0.8695652 0.83333333 0.85106383
## 6      6  2 18  1 29    TRUE     0.06 0.1000000 0.06451613 0.07843137
## 7      7  0  0  0  0   FALSE      NaN        NA         NA         NA
## 8      8 18  4 25  3   FALSE     0.86 0.8181818 0.85714286 0.83720930
## 9      9 21  4 17  8   FALSE     0.76 0.8400000 0.72413793 0.77777778
## 10    10 20  1 25  4   FALSE     0.90 0.9523810 0.83333333 0.88888889
```


``` r
# Calculate metrics
print(paste('Precision', sim$summary$precision, 'Recall', sim$summary$recall, 'F1', sim$summary$f1, 'Accuracy', sim$summary$accuracy))
```

```
## [1] "Precision 0.801324503311258 Recall 0.695402298850575 F1 0.744615384615385 Accuracy 0.762857142857143"
```

``` r
plot(x=seq_len(nrow(df)), y=df$serie2, col=as.numeric(df[[target]]))
abline(v=250, col='blue', lty=2)
for (drift_index in sim$drifts) {
  abline(v=drift_index*batch_size, col='red', lty=2)
}
```

![plot of chunk unnamed-chunk-9](fig/dfr_hddm/unnamed-chunk-9-1.png)
