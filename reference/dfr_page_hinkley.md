# Adapted Page Hinkley method

The Page-Hinkley test is a sequential change-point detector that
monitors the cumulative deviation of a signal from its running mean and
signals a change when that deviation departs from its running minimum by
more than a threshold. In this package, the implementation is primarily
used for **virtual concept drift** when it monitors a numeric feature
stream, although the same statistic can also be applied to error streams
to detect **real concept drift**. The method is based on Page (1954).

## Usage

``` r
dfr_page_hinkley(
  target_feat = NULL,
  min_instances = 30,
  delta = 0.005,
  threshold = 50,
  alpha = 1 - 1e-04,
  direction = "increase"
)
```

## Arguments

- target_feat:

  Feature to be monitored.

- min_instances:

  The minimum number of instances before detecting change

- delta:

  The delta factor for the Page Hinkley test

- threshold:

  The change detection threshold (lambda)

- alpha:

  The forgetting factor, used to weight the observed value and the mean

- direction:

  Which changes of the mean are detected: `"increase"` (the default, as
  in the reference implementation), `"decrease"` or `"both"`.

## Value

`dfr_page_hinkley` object

## Details

Missing observations are skipped instead of being imputed.

## References

Page, E. S. (1954). Continuous inspection schemes. *Biometrika*,
41(1/2), 100-115. <doi:10.2307/2333009>

## Examples

``` r
# Load Heimdall so the detector and built-in datasets are available.
library(daltoolbox)
library(heimdall)

# Fix the seed to keep the example reproducible.
seed <- 1
set.seed(seed)

# Load the synthetic univariate stream used in the walkthrough.
data(st_drift_examples)
serie <- st_drift_examples$uv_virtual_drift

# Plot the monitored variable before starting the sequential updates.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")

# Instantiate the Page-Hinkley detector, watching for both increases and decreases of the mean.
model <- dfr_page_hinkley(
  target_feat = "serie", min_instances = 10,
  delta = 2.0, threshold = 15, direction = "both"
)

# Run the sequential detection loop and record every drift alarm.
sim <- fit(stream_detection(model), serie$serie)
detection <- sim$events

# Print the drift positions detected by Page-Hinkley.
detection[detection$type == "drift", ]
#>     idx event  type
#> 202 202  TRUE drift
#> 340 340  TRUE drift
#> 409 409  TRUE drift

# Overlay the detected drifts on the original numeric stream.
plot(seq_len(nrow(serie)), serie$serie, xlab = "", ylab = "serie")
for (drift_index in detection[detection$type == "drift", "idx"]) {
  abline(v = drift_index, col = "red", lty = 2)
}


print(paste("Successfull run at", Sys.time()))
#> [1] "Successfull run at 2026-12-09 12:44:43.045794"
```
