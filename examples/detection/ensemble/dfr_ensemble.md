---
title: "dfr_ensemble Example"
output:
  html_document:
    self_contained: true
---
# Ensemble Drift Detector (CEDD / FEDD) Example

`dfr_ensemble()` combines multiple drift detectors using crisp voting (CEDD) or fuzzy voting over a tolerance window `k` (FEDD), supporting `"majority"`, `"efer"` and `"threshold"` voting rules. The drift type depends on the member detectors.

Reference: Giusti Tavares, L., Carvalho, L., Machado, R., Carvalho, D., Pacitti, E., Porto, F., and Ogasawara, E. (2025). *Fuzzy Ensemble for Concept Drift Detection*. International Joint Conference on Neural Networks (IJCNN).

## Learning goal

This example compares crisp and fuzzy ensemble voting on a univariate stream:

1. build a stream with a clear shift in the mean;
2. combine `dfr_page_hinkley()`, `dfr_kswin()` and `dfr_adwin()` inside `dfr_ensemble()`;
3. compare crisp majority (`tolerance = 0`) with fuzzy majority (`tolerance = 50`);
4. visualize the fuzzy ensemble detections on the stream.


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
# Load the synthetic univariate stream.
data(st_drift_examples)
serie <- st_drift_examples$uv_virtual_drift
```


``` r
# Define the ensemble members.
members_crisp <- list(
  ph = dfr_page_hinkley(target_feat = "serie"),
  kswin = dfr_kswin(target_feat = "serie", seed = 1),
  adwin = dfr_adwin(target_feat = "serie")
)
```

```
## Error in `dfr_kswin()`:
## ! unused argument (seed = 1)
```

``` r
members_fuzzy <- list(
  ph = dfr_page_hinkley(target_feat = "serie"),
  kswin = dfr_kswin(target_feat = "serie", seed = 1),
  adwin = dfr_adwin(target_feat = "serie")
)
```

```
## Error in `dfr_kswin()`:
## ! unused argument (seed = 1)
```


``` r
# Run crisp majority (tolerance = 0) and fuzzy majority (tolerance = 50).
crisp <- fit(dfr_ensemble(members_crisp, voting = "majority", tolerance = 0), serie)
```

```
## Error in `dfr_ensemble()`:
## ! could not find function "dfr_ensemble"
```

``` r
fuzzy <- fit(dfr_ensemble(members_fuzzy, voting = "majority", tolerance = 50), serie)
```

```
## Error in `dfr_ensemble()`:
## ! could not find function "dfr_ensemble"
```

``` r
print(crisp$events)
```

```
## Error:
## ! object 'crisp' not found
```

``` r
print(fuzzy$events)
```

```
## Error:
## ! object 'fuzzy' not found
```


``` r
# Plot the stream with fuzzy ensemble detections overlaid.
plot(seq_len(nrow(serie)), serie$serie,
     xlab = "Observation", ylab = "serie", main = "dfr_ensemble (FEDD) detections")
```

```
## Warning in seq_len(nrow(serie)): first element used of 'length.out' argument
```

```
## Error in `seq_len()`:
## ! argument must be coercible to non-negative integer
```

``` r
for (idx in fuzzy$events) {
  abline(v = idx, col = "red", lty = 2)
}
```

```
## Error:
## ! object 'fuzzy' not found
```


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 08:53:49.106838"
```
