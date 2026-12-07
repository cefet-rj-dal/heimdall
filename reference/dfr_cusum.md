# Cumulative Sum for Concept Drift Detection (CUSUM) method

CUSUM is a sequential analysis procedure that accumulates deviations in
a monitored signal and raises an alarm when the cumulative evidence
exceeds a threshold. In this package, the detector is implemented as an
error-based monitor, so it is primarily intended for **real concept
drift** affecting predictive performance. The concept-drift adaptation
follows the sequential change-detection literature discussed by
Muthukrishnan, Berg, and Wu (2007) <doi:10.1109/ICDMW.2007.89>.

## Usage

``` r
dfr_cusum(lambda = 50, delta = 0.005, min_instances = 30)
```

## Arguments

- lambda:

  Detection threshold: a drift is reported when the cumulative sum
  exceeds it. Lower values react faster at the cost of more false
  alarms.

- delta:

  Tolerance subtracted at every step, i.e. the increase of the error
  rate that is still considered acceptable.

- min_instances:

  Minimum number of observations before a drift can be reported.

## Value

`dfr_cusum` object

## Details

The detector follows the `CusumDM` detector of MOA: it accumulates
`max(0, sum + x - mean - delta)`, where `mean` is the running error
rate, so it reacts to an increase of the error rate whatever its level.
After a drift is reported the statistics restart from scratch. Missing
values are treated as correct predictions (`0`).

Up to version 1.3.0, `dfr_cusum()` accumulated `+1` for every error and
`-1` for every correct prediction, so it could only detect error rates
above 50%.

## References

Muthukrishnan, S., Berg, E., and Wu, Y. (2007). Sequential change
detection on data streams. In *Seventh IEEE International Conference on
Data Mining Workshops (ICDMW 2007)*. <doi:10.1109/ICDMW.2007.89>

## Examples

``` r
# Load Heimdall and the synthetic benchmark stream.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
seed <- 1
set.seed(seed)

# Load the error stream: 1 = wrong prediction, 0 = correct prediction.
# The error rate rises from about 10% to 50% at row 250 (real drift).
data(st_drift_examples)
data <- st_drift_examples$uv_error_real_drift

# Plot the binary monitored stream used by CUSUM.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")


# Instantiate the CUSUM detector. A lower threshold (lambda = 10) reacts sooner
# to the persistent increase in errors.
model <- dfr_cusum(lambda = 10)

# Update the detector sequentially over the binary stream.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events

# Print the drift alarms produced by the detector.
detection[detection$type == "drift", ]
#>     idx event  type
#> 260 260  TRUE drift

# Show the detected drifts over the rolling error rate (window of 30 rows).
rolling_error <- stats::filter(data$error, rep(1 / 30, 30), sides = 1)
plot(seq_len(nrow(data)), rolling_error, type = "l", xlab = "", ylab = "Rolling error rate")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}
```
