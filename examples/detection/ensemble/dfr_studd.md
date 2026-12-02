---
title: "dfr_studd Example"
output:
  html_document:
    self_contained: true
---
# Student-Teacher Unsupervised Drift Detection (STUDD) Example

`dfr_studd()` trains a student model to mimic a teacher classifier on initial data and monitors the student-teacher disagreement stream with Page-Hinkley. True labels are requested only after a drift alarm to retrain the models. It detects **virtual concept drift** affecting the decision boundary.

Reference: Cerqueira, V., Gomes, H. M., Bifet, A., and Torgo, L. (2023). *STUDD: A student-teacher method for unsupervised concept drift detection*. Machine Learning, 112, 4351-4378. <doi:10.1007/s10994-022-06188-7>

## Learning goal

This example shows how to run `dfr_studd()` with a `daltoolbox` classifier:

1. build a 2D classification stream where observations concentrate near the class boundary after row 1200;
2. wrap a random forest teacher (`cla_rf()`) inside `dfr_studd()`;
3. run `fit()` and inspect the drift alarms and number of labels requested (`model$labels_used`);
4. visualize the disagreement stream and detected drifts.


``` r
# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)
```


``` r
# Fix the seed for reproducibility.
set.seed(1)
```


``` r
# Two classes separated by x1 + x2 = 0; after row 1200 points cluster near the boundary.
n <- 2400
x <- matrix(stats::rnorm(n * 2), ncol = 2)
x[1201:n, 2] <- -x[1201:n, 1] + stats::rnorm(1200, 0, 0.2)
y <- ifelse(x[, 1] + x[, 2] > 0, "a", "b")
stream <- data.frame(x1 = x[, 1], x2 = x[, 2], class = y)
```


``` r
# Configure teacher classifier and run STUDD.
teacher <- cla_rf("class", c("a", "b"), ntree = 20)
detector <- dfr_studd(
  teacher,
  detector = dfr_page_hinkley(delta = 0.001, threshold = 20),
  window_size = 400,
  seed = 1
)
```

```
## Error in `dfr_studd()`:
## ! could not find function "dfr_studd"
```

``` r
model <- fit(detector, stream)
```

```
## Error:
## ! object 'detector' not found
```

``` r
drifts <- which(model$drifter_output$drift == 1)
```

```
## Error:
## ! object 'model' not found
```

``` r
print(drifts)
```

```
## Error:
## ! object 'drifts' not found
```

``` r
print(paste("Labels used:", model$labels_used, "out of", nrow(stream)))
```

```
## Error:
## ! object 'model' not found
```


``` r
# Plot the rolling student-teacher mimicking error and detected drifts.
err <- model$drifter_output$error
```

```
## Error:
## ! object 'model' not found
```

``` r
rolling_err <- stats::filter(ifelse(is.na(err), 0, err), rep(1 / 50, 50), sides = 1)
```

```
## Error:
## ! object 'err' not found
```

``` r
plot(seq_along(rolling_err), rolling_err, type = "l",
     xlab = "Observation", ylab = "Rolling mimicking error",
     main = "dfr_studd mimicking error and alarms")
```

```
## Error:
## ! object 'rolling_err' not found
```

``` r
abline(v = 1200, col = "blue", lty = 2)
```

```
## Error in `int_abline()`:
## ! plot.new has not been called yet
```

``` r
for (idx in drifts) {
  abline(v = idx, col = "red", lty = 2)
}
```

```
## Error:
## ! object 'drifts' not found
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 08:53:49.577843"
```
