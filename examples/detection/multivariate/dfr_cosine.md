---
title: "dfr_cosine Example"
output:
  html_document:
    self_contained: true
---


# Cosine Similarity Embedding Drift Example

`dfr_cosine()` monitors high-dimensional embedding vectors by computing the average cosine similarity of each incoming embedding against a baseline reference set, averaged over a window. When the window score drops below `threshold`, a **virtual concept drift** is reported.

**Reference:** Nigenda, D., Karnin, Z., Zafar, M. B., Ramesha, R., Tan, A., Donini, M., and Kenthapadi, K. (2022). *Amazon SageMaker Model Monitor: A System for Real-Time Insights into Deployed Machine Learning Models*. Proceedings of the 28th ACM SIGKDD Conference on Knowledge Discovery and Data Mining, 3671-3681. <doi:10.1145/3534678.3539145>

## Learning goal

This example is a compact template for multivariate drift monitoring with Heimdall. Cosine is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`). Because Cosine only sees the **direction** of each observation, the streams are first moved away from the origin, as justified in the next section.


``` r
# Load Heimdall and the built-in synthetic data streams.
library(daltoolbox)
```

```
## 
## Attaching package: 'daltoolbox'
```

```
## The following object is masked from 'package:base':
## 
##     transform
```

``` r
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

## Why add a constant to the features?

Cosine scores each observation by the cosine of the angle between it and the average direction of the reference observations. It ignores how far an observation is from the origin, so it can only detect drifts that **change the direction** of the observations.

The synthetic streams are centred on the origin before the drift. Their observations point in every direction, so the reference has no stable direction: the average of their unit vectors is almost zero. Every score is then close to zero, both before and after the drift, and no threshold can separate the two periods.


``` r
# Average direction of a set of observations: the mean of their unit vectors.
# Its length is close to 1 when the observations point the same way and close to 0 when they do not.
mean_direction <- function(x) {
  x <- as.matrix(x)
  colMeans(x / sqrt(rowSums(x^2)))
}

# Plot a stream on the feature plane: observations before (black) and after (red) the drift,
# with arrows from the origin for the reference direction (first 200 rows, black) and the
# direction after the drift (red). Arrow length = 20 x length of the average direction.
plot_directions <- function(x) {
  plot(x$serie1, x$serie2, col = ifelse(seq_len(nrow(x)) <= 250, "black", "red"), asp = 1,
       xlab = "serie1", ylab = "serie2")
  for (part in list(list(rows = 1:200, color = "black"), list(rows = 251:nrow(x), color = "red"))) {
    direction <- 20 * mean_direction(x[part$rows, ])
    arrows(0, 0, direction[1], direction[2], col = "white", lwd = 5, length = 0.1)
    arrows(0, 0, direction[1], direction[2], col = part$color, lwd = 2, length = 0.1)
  }
  points(0, 0, pch = 3)
}
```


``` r
# Plot the original mean-shift stream with its directions.
# The reference arrow is very short: the observations point in every direction.
original <- st_drift_examples$mv_vct_real_drift[, features]
print(round(mean_direction(original[1:200, ]), 2))
```

```
## serie1 serie2 
##  -0.06  -0.07
```

``` r
plot_directions(original)
```

![plot of chunk unnamed-chunk-5](fig/dfr_cosine/unnamed-chunk-5-1.png)


``` r
# Cosine scores of the original stream: they stay near zero, before and after the drift.
scores <- fit(dfr_cosine(n_reference = 200, window_size = 50, threshold = 0.9), original)$drifter_output$score
plot(seq_along(scores), scores, ylim = c(-1.05, 1.05), xlab = "", ylab = "Cosine score")
abline(h = 0.9, lty = 3)
```

![plot of chunk unnamed-chunk-6](fig/dfr_cosine/unnamed-chunk-6-1.png)

Adding a constant of 5 to `serie1` moves the stream away from the origin. Before the drift, the observations then point along the `serie1` axis, which gives the reference a clear direction. After the mean shift, the cloud moves to about (20, 15), which is a different direction, and the scores drop.

The constant goes to `serie1` only. Adding it to both features would move the cloud to (5, 5) before the drift and to (20, 20) after it, on the same diagonal, so the direction would not change and Cosine would not see the drift.


``` r
# Plot the shifted mean-shift stream with its directions.
# The reference arrow now points along serie1, and the arrow after the drift points elsewhere.
shifted <- original
shifted$serie1 <- shifted$serie1 + 5
print(round(mean_direction(shifted[1:200, ]), 2))
```

```
## serie1 serie2 
##   0.98  -0.01
```

``` r
plot_directions(shifted)
```

![plot of chunk unnamed-chunk-7](fig/dfr_cosine/unnamed-chunk-7-1.png)


``` r
# Cosine scores of the shifted stream: close to 1 before the drift and lower after it.
scores <- fit(dfr_cosine(n_reference = 200, window_size = 50, threshold = 0.9), shifted)$drifter_output$score
plot(seq_along(scores), scores, ylim = c(-1.05, 1.05), xlab = "", ylab = "Cosine score")
abline(h = 0.9, lty = 3)
```

![plot of chunk unnamed-chunk-8](fig/dfr_cosine/unnamed-chunk-8-1.png)

After the shift the scores fall to about 0.77, which is still high in absolute terms, so this example uses `threshold=0.9` instead of the default 0.5. In the variance-shift stream the direction barely changes: the cloud only spreads out, so the alarm is driven by the scattered observations that point away from the reference. Averaging the scores over windows of 50 observations keeps a single alarm in both streams.

## Mean shift (`mv_vct_real_drift`)

Both features shift their mean by +15 at observation 250.


``` r
# Load the stream with a mean shift and add 5 to serie1 (see the section above).
data <- st_drift_examples$mv_vct_real_drift
data$serie1 <- data$serie1 + 5
```


``` r
# Plot the features monitored by Cosine.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-10](fig/dfr_cosine/unnamed-chunk-10-1.png)

![plot of chunk unnamed-chunk-10](fig/dfr_cosine/unnamed-chunk-10-2.png)


``` r
# Instantiate the Cosine detector.
# Use the first 200 rows as reference and average the scores over windows of 50 rows.
model <- dfr_cosine(n_reference = 200, window_size = 50, threshold = 0.9)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where Cosine detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 300 300  TRUE drift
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

![plot of chunk unnamed-chunk-14](fig/dfr_cosine/unnamed-chunk-14-1.png)

![plot of chunk unnamed-chunk-14](fig/dfr_cosine/unnamed-chunk-14-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift and add 5 to serie1 (see the section above).
data <- st_drift_examples$mv_vdp_real_drift
data$serie1 <- data$serie1 + 5
```


``` r
# Plot the features monitored by Cosine.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-16](fig/dfr_cosine/unnamed-chunk-16-1.png)

![plot of chunk unnamed-chunk-16](fig/dfr_cosine/unnamed-chunk-16-2.png)


``` r
# Instantiate the Cosine detector.
# Use the first 200 rows as reference and average the scores over windows of 50 rows.
model <- dfr_cosine(n_reference = 200, window_size = 50, threshold = 0.9)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where Cosine detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 300 300  TRUE drift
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

![plot of chunk unnamed-chunk-20](fig/dfr_cosine/unnamed-chunk-20-1.png)

![plot of chunk unnamed-chunk-20](fig/dfr_cosine/unnamed-chunk-20-2.png)

