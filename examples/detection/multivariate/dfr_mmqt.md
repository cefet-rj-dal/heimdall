---
title: "dfr_mmqt Example"
output:
  html_document:
    self_contained: true
---


# Multimodal QuantTree (MMQT) Example

`dfr_mmqt()` fits one QuantTree histogram per modality discovered via k-means on initial training batches, then tests each incoming batch against its closest modality. It targets **virtual concept drift** in multimodal batch streams.

**Reference:** Stucchi, D., Carrera, D., and Boracchi, G. (2023). *Kernel-Based and QuantTree Multimodal Change Detection in Data Streams*. IEEE Transactions on Neural Networks and Learning Systems. <doi:10.1109/TNNLS.2022.3176731>

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. MMQT is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


``` r
# Load Heimdall and the built-in synthetic data streams.
library(daltoolbox)
library(heimdall)
```


``` r
# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)
```


``` r
# Load the synthetic streams and choose the monitored features.
data(st_drift_examples)
features <- c("serie1", "serie2")
```

## Mean shift (`mv_vct_real_drift`)

Both features shift their mean by +15 at observation 250.


``` r
# Load the stream with a mean shift.
data <- st_drift_examples$mv_vct_real_drift
```


``` r
# Plot the features monitored by MMQT.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_mmqt/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_mmqt/unnamed-chunk-5-2.png)


``` r
# Instantiate the MMQT detector.
# Train on the first 9 batches of 25 rows and test each following batch.
model <- dfr_mmqt(nu = 25, n_train_batches = 9, bins = 4, n_repeats = 2, n_sim = 500, seed = 1)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where MMQT detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 275 275  TRUE drift
```


``` r
# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}
```

![plot of chunk unnamed-chunk-9](fig/dfr_mmqt/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_mmqt/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by MMQT.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_mmqt/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_mmqt/unnamed-chunk-11-2.png)


``` r
# Instantiate the MMQT detector.
# Train on the first 9 batches of 25 rows and test each following batch.
model <- dfr_mmqt(nu = 25, n_train_batches = 9, bins = 4, n_repeats = 2, n_sim = 500, seed = 1)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where MMQT detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 275 275  TRUE drift
```


``` r
# Show the detected drifts over each monitored feature.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
  for (drift_index in detection[detection$type == "drift", "idx"]) {
    abline(v = drift_index, col = "red", lty = 2)
  }
}
```

![plot of chunk unnamed-chunk-15](fig/dfr_mmqt/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_mmqt/unnamed-chunk-15-2.png)

