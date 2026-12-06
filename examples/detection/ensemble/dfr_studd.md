---
title: "dfr_studd Example"
output:
  html_document:
    self_contained: true
---


# Student-Teacher Unsupervised Drift Detection (STUDD) Example

`dfr_studd()` trains a teacher classifier on an initial labelled window and a student classifier that imitates the teacher's predictions. During monitoring, it uses no labels: each observation is classified by both models, and Page-Hinkley monitors the stream of disagreements between them. When the inputs move to a region where the two models disagree, an alarm is raised and the labels of the most recent window are requested to retrain both models. STUDD detects **virtual concept drift** that affects the models' decisions.

**Reference:** Cerqueira, V., Gomes, H. M., Bifet, A., and Torgo, L. (2023). *STUDD: A student-teacher method for unsupervised concept drift detection*. Machine Learning, 112, 4351-4378. <doi:10.1007/s10994-022-06188-7>

## Learning goal

This example is a compact template for student-teacher drift monitoring with Heimdall. STUDD is applied to two bivariate streams whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`). The `target` column of each stream is the class used to train the teacher.

The student must be a different kind of model than the teacher. A copy of the teacher would learn the same decision rule and agree with it everywhere, even after the drift. In this example, the teacher is an SVM and the student is a k-nearest neighbours classifier. They agree on the training region but disagree on the regions the drifted observations move into.


``` r
# Load daltoolbox, Heimdall and the built-in synthetic data streams.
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
# Load the stream with a mean shift and turn the boolean target into class labels.
data <- st_drift_examples$mv_vct_real_drift
data$target <- factor(ifelse(data$target, "yes", "no"), levels = c("no", "yes"))
```


``` r
# Plot the features monitored by STUDD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-5](fig/dfr_studd/unnamed-chunk-5-1.png)

![plot of chunk unnamed-chunk-5](fig/dfr_studd/unnamed-chunk-5-2.png)


``` r
# Instantiate the STUDD detector.
# Train an SVM teacher and a k-NN student on the first 150 rows, and monitor their
# disagreements with Page-Hinkley.
model <- dfr_studd(
  cla_svm("target", c("no", "yes")),
  student = cla_knn("target", c("no", "yes"), k = 5),
  detector = dfr_page_hinkley(min_instances = 10, delta = 0.001, threshold = 4),
  window_size = 150,
  seed = seed
)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, c(features, "target")])
detection <- sim$events
```


``` r
# Print the positions where STUDD detected drift.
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

![plot of chunk unnamed-chunk-9](fig/dfr_studd/unnamed-chunk-9-1.png)

![plot of chunk unnamed-chunk-9](fig/dfr_studd/unnamed-chunk-9-2.png)

## Variance shift (`mv_vdp_real_drift`)

The standard deviation of both features grows from 1 to 2 at observation 250.


``` r
# Load the stream with a variance shift and turn the boolean target into class labels.
data <- st_drift_examples$mv_vdp_real_drift
data$target <- factor(ifelse(data$target, "yes", "no"), levels = c("no", "yes"))
```


``` r
# Plot the features monitored by STUDD.
for (feature in features) {
  plot(seq_len(nrow(data)), data[[feature]], xlab = "", ylab = feature)
}
```

![plot of chunk unnamed-chunk-11](fig/dfr_studd/unnamed-chunk-11-1.png)

![plot of chunk unnamed-chunk-11](fig/dfr_studd/unnamed-chunk-11-2.png)


``` r
# Instantiate the STUDD detector.
# Train an SVM teacher and a k-NN student on the first 150 rows, and monitor their
# disagreements with Page-Hinkley.
model <- dfr_studd(
  cla_svm("target", c("no", "yes")),
  student = cla_knn("target", c("no", "yes"), k = 5),
  detector = dfr_page_hinkley(min_instances = 10, delta = 0.001, threshold = 4),
  window_size = 150,
  seed = seed
)
```


``` r
# Process the stream sequentially and store the drift alarms.
sim <- fit(stream_detection(model), data[, c(features, "target")])
detection <- sim$events
```


``` r
# Print the positions where STUDD detected drift.
detection[detection$type == "drift", ]
```

```
##     idx event  type
## 318 318  TRUE drift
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

![plot of chunk unnamed-chunk-15](fig/dfr_studd/unnamed-chunk-15-1.png)

![plot of chunk unnamed-chunk-15](fig/dfr_studd/unnamed-chunk-15-2.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-06 16:48:21.94353"
```

