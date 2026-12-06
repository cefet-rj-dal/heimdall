---
title: "dfr_indid Example"
output:
  html_document:
    self_contained: true
---


# InDiD (Instant Disorder Detection) Example

`dfr_indid()` wraps a sequence-to-sequence LSTM model trained with the InDiD (or BCE) loss (`indid()`) to output the probability of a change point at every step of an incoming stream. It detects **virtual concept drift**.

**Reference:** Romanenkova, E., Stepikin, A., Morozov, M., and Zaytsev, A. (2022). *InDiD: Instant disorder detection via a principled neural network*. Proceedings of the 30th ACM International Conference on Multimedia, 3152-3162. <doi:10.1145/3503161.3548182>

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. InDiD is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`).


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

## Train the change-point model

InDiD learns from labelled example sequences, so it is trained once before monitoring. The training sequences are simulated and **standardized** (mean 0, standard deviation 1): the detector standardizes the stream with the statistics of a reference period (`reference_size`), collected again after every drift so that the new regime becomes the new normal. A share of the sequences contains a generic change (a mean shift or a larger spread) at a random position; the rest are stationary, which keeps the model from raising alarms just because time passes.


``` r
# Simulate standardized training sequences of 32 observations with two features.
# A share p_change of them contains a change at a random position: a mean shift of
# 3 to 6 standard deviations or a 2- to 3-fold larger spread. Labels mark the
# observations after the change.
make_sequences <- function(n, seq_len = 32, p_change = 0.3) {
  x <- array(stats::rnorm(n * seq_len * 2), c(n, seq_len, 2))
  labels <- matrix(0, n, seq_len)
  for (i in which(stats::runif(n) < p_change)) {
    after <- sample(2:seq_len, 1):seq_len
    if (stats::runif(1) < 0.5) {
      x[i, after, ] <- x[i, after, ] + sample(c(-1, 1), 1) * stats::runif(1, 3, 6)
    } else {
      x[i, after, ] <- x[i, after, ] * stats::runif(1, 2, 3)
    }
    labels[i, after] <- 1
  }
  list(x = x, labels = labels)
}

train <- make_sequences(400)
```


``` r
# Train the InDiD model, a small LSTM that outputs the probability of a change at each step.
indid_model <- indid(train$x, train$labels, hidden_size=8, learning_rate = 0.02, epochs = 100, seed = seed)
```

## Mean shift (`mv_vct_real_drift`)

Both features shift their mean by +15 at observation 250.


``` r
# Load the stream with a mean shift.
data <- st_drift_examples$mv_vct_real_drift
```


``` r
# Plot the features monitored by InDiD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-7](fig/dfr_indid/unnamed-chunk-7-1.png)

![plot of chunk unnamed-chunk-7](fig/dfr_indid/unnamed-chunk-7-2.png)


``` r
# Instantiate the InDiD detector.
# The first 30 rows after each reset form the reference used to standardize the stream,
# and the LSTM state restarts every 32 rows, the length of the training sequences.
model <- dfr_indid(indid_model, threshold = 0.8, horizon = 32, reference_size = 30)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where InDiD detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 251 251  TRUE drift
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

![plot of chunk unnamed-chunk-11](fig/dfr_indid/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_indid/unnamed-chunk-11-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by InDiD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-13](fig/dfr_indid/unnamed-chunk-13-1.png)

![plot of chunk unnamed-chunk-13](fig/dfr_indid/unnamed-chunk-13-2.png)


``` r
# Instantiate the InDiD detector.
# The first 30 rows after each reset form the reference used to standardize the stream,
# and the LSTM state restarts every 32 rows, the length of the training sequences.
model <- dfr_indid(indid_model, threshold = 0.8, horizon = 32, reference_size = 30)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where InDiD detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 255 255  TRUE drift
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

![plot of chunk unnamed-chunk-17](fig/dfr_indid/unnamed-chunk-17-1.png)

![plot of chunk unnamed-chunk-17](fig/dfr_indid/unnamed-chunk-17-2.png)

