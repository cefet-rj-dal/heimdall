---
title: "dfr_aedd Example"
output:
  html_document:
    self_contained: true
---


# AEDD Example

AEDD is an unsupervised multivariate detector based on autoencoder reconstruction error. The intuition is that if recent data become harder to reconstruct than historical data, the feature distribution may have changed.

In this example, AEDD is used on a multivariate stream, so the interpretation is **virtual concept drift**.

**Reference:** Kaminskyi, D., Li, B., and Muller, E. (2022). *Reconstruction-based unsupervised drift detection over multivariate streaming data*. IEEE ICDMW. <doi:10.1109/ICDMW58026.2022.00109>

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. AEDD is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


``` r
# Load Heimdall and the built-in synthetic data streams.
library(daltoolbox)
library(daltoolboxdp)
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
# Plot the features monitored by AEDD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_aedd/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_aedd/unnamed-chunk-5-2.png)


``` r
# The autoencoder expects values in [0, 1], so rescale the features.
# For simplicity the scale is learned on the whole stream; in production, learn
# it on a reference period and apply it to the incoming data.
monitored <- data[, features]
monitored <- transform(fit(minmax(), monitored), monitored)
```


``` r
# Instantiate the AEDD detector with the simplest autoencoder: a dense encoder-decoder
# (autoenc_ed) that compresses the two features into one latent value. random_state makes
# the training reproducible. Compare reconstruction errors in windows of 100 rows every 10 rows.
model <- dfr_aedd(
  encoding_size = 1,
  ae_class <- autoenc_ed,
    window_size=100,
  monitoring_step = 10
)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), monitored)
detection <- sim$events
```


``` r
# Print the positions where AEDD detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 270 270  TRUE drift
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

![plot of chunk unnamed-chunk-10](fig/dfr_aedd/unnamed-chunk-10-1.png)

![plot of chunk unnamed-chunk-10](fig/dfr_aedd/unnamed-chunk-10-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by AEDD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-12](fig/dfr_aedd/unnamed-chunk-12-1.png)

![plot of chunk unnamed-chunk-12](fig/dfr_aedd/unnamed-chunk-12-2.png)


``` r
# The autoencoder expects values in [0, 1], so rescale the features.
# For simplicity the scale is learned on the whole stream; in production, learn
# it on a reference period and apply it to the incoming data.
monitored <- data[, features]
monitored <- transform(fit(minmax(), monitored), monitored)
```


``` r
# Instantiate the AEDD detector with the simplest autoencoder: a dense encoder-decoder
# (autoenc_ed) that compresses the two features into one latent value. random_state makes
# the training reproducible. Compare reconstruction errors in windows of 100 rows every 10 rows.
model <- dfr_aedd(
  encoding_size = 1,
  ae_class <- autoenc_ed,
    window_size=100,
  monitoring_step = 10
)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), monitored)
detection <- sim$events
```


``` r
# Print the positions where AEDD detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 290 290  TRUE drift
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

![plot of chunk unnamed-chunk-17](fig/dfr_aedd/unnamed-chunk-17-1.png)

![plot of chunk unnamed-chunk-17](fig/dfr_aedd/unnamed-chunk-17-2.png)

