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
members_fuzzy <- list(
  ph = dfr_page_hinkley(target_feat = "serie"),
  kswin = dfr_kswin(target_feat = "serie", seed = 1),
  adwin = dfr_adwin(target_feat = "serie")
)
```


``` r
# Run crisp majority (tolerance = 0) and fuzzy majority (tolerance = 50).
crisp <- fit(dfr_ensemble(members_crisp, voting = "majority", tolerance = 0), serie)
fuzzy <- fit(dfr_ensemble(members_fuzzy, voting = "majority", tolerance = 50), serie)
print(crisp$events)
```

```
## integer(0)
```

``` r
print(fuzzy$events)
```

```
## [1] 203 282 478
```


``` r
# Plot the stream with fuzzy ensemble detections overlaid.
plot(seq_len(nrow(serie)), serie$serie,
     xlab = "Observation", ylab = "serie", main = "dfr_ensemble (FEDD) detections")
for (idx in fuzzy$events) {
  abline(v = idx, col = "red", lty = 2)
}
```

![plot of chunk unnamed-chunk-6](fig/dfr_ensemble/unnamed-chunk-6-1.png)


``` r
print(paste("Successfull run at", Sys.time()))
```

```
## [1] "Successfull run at 2026-12-02 13:27:57.556803"
```
