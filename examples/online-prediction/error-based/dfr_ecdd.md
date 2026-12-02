---
title: "dfr_ecdd Online Prediction Example"
output:
  html_document: 
    self_contained: true
---
# ECDD Example

ECDD adapts an EWMA control chart to concept drift detection by smoothing the online error stream and checking whether it departs from its expected range. Because it monitors performance-related signals, it is aimed at **real concept drift**.

Reference: Ross, G. J., Adams, N. M., Tasoulis, D. K., and Hand, D. J. (2012). *Exponentially weighted moving average charts for detecting concept drift*. Pattern Recognition Letters, 33(2), 191-198. <doi:10.1016/j.patrec.2011.08.019>

## Learning goal

This example is a compact template for online prediction with distribution-based central-tendency drift monitoring with Heimdall.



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
# Plot the binary stream monitored by ADWIN.
plot(x=seq_len(nrow(df)), y=df$serie, col=df$target)
```

![plot of chunk unnamed-chunk-4](fig/dfr_ecdd/unnamed-chunk-4-1.png)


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
  drift_method=dfr_ecdd(), # Using ECDD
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
```

``` r
results <- sim$results[, setdiff(names(sim$results), "elapsed")]
```



``` r
# Print the positions where DDM detected drift.
results
```

```
##    batch tp fp tn fn drifted accuracy precision   recall        f1
## 1      1  0  0  0  0   FALSE      NaN        NA       NA        NA
## 2      2  0  0  0  0   FALSE      NaN        NA       NA        NA
## 3      3 33  0 17  0   FALSE     1.00         1 1.000000 1.0000000
## 4      4 27  0 23  0   FALSE     1.00         1 1.000000 1.0000000
## 5      5 26  0 23  1    TRUE     0.98         1 0.962963 0.9811321
## 6      6  0  0  0  0   FALSE      NaN        NA       NA        NA
## 7      7 26  0 23  1   FALSE     0.98         1 0.962963 0.9811321
## 8      8 24  0 26  0   FALSE     1.00         1 1.000000 1.0000000
## 9      9 19  0 31  0   FALSE     1.00         1 1.000000 1.0000000
## 10    10 24  0 25  1    TRUE     0.98         1 0.960000 0.9795918
```


``` r
# Calculate metrics
print(paste('Precision', sim$summary$precision, 'Recall', sim$summary$recall, 'F1', sim$summary$f1, 'Accuracy', sim$summary$accuracy))
```

```
## [1] "Precision 1 Recall 0.983516483516483 F1 0.991689750692521 Accuracy 0.991428571428571"
```

``` r
plot(x=seq_len(nrow(df)), y=df$serie, col=as.numeric(df[[target]]))
abline(v=250, col='blue', lty=2)
for (drift_index in sim$drifts) {
  abline(v=drift_index*batch_size, col='red', lty=2)
}
```

![plot of chunk unnamed-chunk-9](fig/dfr_ecdd/unnamed-chunk-9-1.png)
