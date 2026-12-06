---
title: "dfr_crisp Example"
output:
  html_document:
    self_contained: true
---


# Crisp Combination Drift Detector Example

`dfr_crisp()` combines several distribution-based detectors into a single decision. Each member keeps monitoring the stream on its own, and a combination rule decides when their alarms amount to a drift. With `"or"`, a drift is reported as soon as any member raises an alarm. With `"and"`, every member must have raised one within the last `fuzzy_window` observations. With `"fuzzy"`, the weights of the recent alarms decay over `fuzzy_window` observations, and a drift is reported when their sum exceeds half the number of members. Because the members are unsupervised distribution-based detectors, the combination detects **virtual concept drift**.

**Reference:** Gama, J., Žliobaitė, I., Bifet, A., Pechenizkiy, M., and Bouchachia, A. (2014). *A survey on concept drift adaptation*. ACM Computing Surveys, 46(4), 1-37. <doi:10.1145/2523813>

## Learning goal

This example is a compact template for combined drift monitoring with Heimdall. The `"and"` rule is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`). The members are a Levene-based detector (LBDD) on each feature and the multivariate KLDIST detector. On its own, the LBDD of `serie1` raises false alarms before the drift. Requiring all members to agree within 50 observations filters them out.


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
# Plot the features monitored by Crisp.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_crisp/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_crisp/unnamed-chunk-5-2.png)


``` r
# Instantiate the Crisp detector.
# Combine an LBDD on each feature with a multivariate KLDIST. A drift is reported when
# all members have raised an alarm within the last 50 observations.
model <- dfr_crisp(
  list(
    lbdd_serie1 = dfr_lbdd(target_feat = "serie1", window_size = 40, alpha = 0.01),
    lbdd_serie2 = dfr_lbdd(target_feat = "serie2", window_size = 40, alpha = 0.01),
    kldist = dfr_kldist(window_size = 100, threshold = 0.1, breaks = 10)
  ),
  combination = "and",
  fuzzy_window = 50
)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where Crisp detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 261 261  TRUE drift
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

![plot of chunk unnamed-chunk-9](fig/dfr_crisp/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_crisp/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift.
data <- st_drift_examples$mv_vdp_real_drift
```


``` r
# Plot the features monitored by Crisp.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_crisp/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_crisp/unnamed-chunk-11-2.png)


``` r
# Instantiate the Crisp detector.
# Combine an LBDD on each feature with a multivariate KLDIST. A drift is reported when
# all members have raised an alarm within the last 50 observations.
model <- dfr_crisp(
  list(
    lbdd_serie1 = dfr_lbdd(target_feat = "serie1", window_size = 40, alpha = 0.01),
    lbdd_serie2 = dfr_lbdd(target_feat = "serie2", window_size = 40, alpha = 0.01),
    kldist = dfr_kldist(window_size = 100, threshold = 0.1, breaks = 10)
  ),
  combination = "and",
  fuzzy_window = 50
)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, features])
detection <- sim$events
```


``` r
# Print the positions where Crisp detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 298 298  TRUE drift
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

![plot of chunk unnamed-chunk-15](fig/dfr_crisp/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_crisp/unnamed-chunk-15-2.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:48:17.397238"
```

