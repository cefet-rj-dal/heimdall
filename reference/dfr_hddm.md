# Adapted Hoeffding Drift Detection Method (HDDM) method

HDDM_A is a sequential detector based on Hoeffding's inequality that
tests whether the mean of the monitored error stream has increased
beyond statistically expected fluctuations. Because this implementation
is error-based, it is primarily targeted at **real concept drift**. The
theoretical basis follows Frias-Blanco et al. (2015)
<doi:10.1109/TKDE.2014.2345382>.

## Usage

``` r
dfr_hddm(
  drift_confidence = 0.001,
  warning_confidence = 0.005,
  two_side_option = TRUE
)
```

## Arguments

- drift_confidence:

  Confidence to the drift

- warning_confidence:

  Confidence to the warning

- two_side_option:

  Option to monitor error increments and decrements (two-sided) or only
  increments (one-sided)

## Value

`dfr_hddm` object

## Details

The detector reports increases of the error rate. With
`two_side_option = TRUE`, a significant decrease restarts the statistics
but is not reported as a drift. Values must be `1` (error) or `0`
(correct prediction), and missing values are treated as correct
predictions (`0`).

## References

Frias-Blanco, I., del Campo-Avila, J., Ramos-Jimenez, G., Morales-Bueno,
R., Ortiz-Diaz, A., and Caballero-Mota, Y. (2015). Online and
nonparametric drift detection methods based on Hoeffding's bounds. *IEEE
Transactions on Knowledge and Data Engineering*, 27(3), 810-823.
<doi:10.1109/TKDE.2014.2345382>

## Examples

``` r
# Load Heimdall and the synthetic stream example.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
seed <- 1
set.seed(seed)

# Load the error stream: 1 = wrong prediction, 0 = correct prediction.
# The error rate rises from about 10% to 50% at row 250 (real drift).
data(st_drift_examples)
data <- st_drift_examples$uv_error_real_drift

# Plot the binary stream that HDDM_A will monitor.
plot(seq_len(nrow(data)), data$error, xlab = "", ylab = "error")


# Instantiate the HDDM_A detector.
model <- dfr_hddm()

# Process the stream sequentially and record the detector alarms.
sim <- fit(stream_detection(model), data$error)
detection <- sim$events

# Print the detected drift points.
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
