# Adapted Early Drift Detection Method (EDDM) method

EDDM extends DDM by monitoring the distance between classification
errors instead of only the error rate, which makes it more sensitive to
gradual degradation. Because it operates on the model error stream, it
is primarily intended for **real concept drift**. The method follows
Baena-Garcia et al. (2006), who proposed EDDM for improved detection of
gradual drift.

## Usage

``` r
dfr_eddm(
  min_instances = 30,
  min_num_errors = 30,
  warning_level = 0.95,
  out_control_level = 0.9
)
```

## Arguments

- min_instances:

  The minimum number of instances before detecting change

- min_num_errors:

  The minimum number of errors before detecting change

- warning_level:

  Necessary level for warning zone

- out_control_level:

  Necessary level for a positive drift detection

## Value

`dfr_eddm` object

## Details

EDDM monitors the distance between consecutive errors, which makes it
sensitive to gradual drifts but also prone to false alarms when the
error rate is high. `warning_level` must not be lower than
`out_control_level`. Values must be `1` (error) or `0` (correct
prediction), and missing values are treated as correct predictions
(`0`).

## References

Baena-Garcia, M., del Campo-Avila, J., Fidalgo, R., Bifet, A., Gavalda,
R., and Morales-Bueno, R. (2006). Early drift detection method. In
*Fourth International Workshop on Knowledge Discovery from Data
Streams*.

## Examples

``` r
# Load Heimdall and the built-in synthetic stream.
library(daltoolbox)
library(heimdall)

# Fix the seed so the results are reproducible.
seed <- 1
set.seed(seed)

# Load the error stream: 1 = wrong prediction, 0 = correct prediction.
# The error rate rises from about 10% to 50% at row 250 (real drift).
data(st_drift_examples)
data <- st_drift_examples$uv_error_real_drift

# Visualize the binary stream that EDDM will monitor.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")


# Instantiate the EDDM detector. A stricter drift level (out_control_level = 0.8)
# ignores the natural fluctuation of the distance between errors.
model <- dfr_eddm(out_control_level = 0.8)

# Process the stream sequentially and store each detected alarm.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events

# Print the drift alarms returned by EDDM.
detection[detection$type == "drift", ]
#>     idx event  type
#> 266 266  TRUE drift

# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```
