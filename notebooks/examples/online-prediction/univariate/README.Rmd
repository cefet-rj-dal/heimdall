# Univariate Distribution Detectors (Virtual Drift) — Online Prediction

Reactive retraining (`adp_retrain()`) triggered by univariate distribution shifts on a monitored feature, enabling label-free drift detection before accuracy collapses.

- [dfr_adwin.md](dfr_adwin.md) — `adp_retrain()` + `dfr_adwin()`: Adaptive Windowing — dynamically resizes a sliding window when sub-window means diverge.
- [dfr_page_hinkley.md](dfr_page_hinkley.md) — `adp_retrain()` + `dfr_page_hinkley()`: Page-Hinkley Test — classic sequential cumulative test for abrupt mean shifts.
- [dfr_kswin.md](dfr_kswin.md) — `adp_retrain()` + `dfr_kswin()`: Kolmogorov-Smirnov Windowing — sliding-window two-sample Kolmogorov-Smirnov test.
- [dfr_lbdd.md](dfr_lbdd.md) — `adp_retrain()` + `dfr_lbdd()`: Levene-Based Drift Detection — monitors changes in spread (variance) across windows.
- [dfr_mcdd.md](dfr_mcdd.md) — `adp_retrain()` + `dfr_mcdd()`: Mean Comparison Drift Detection — monitors shifts in the central tendency (location) of the feature.
- [dfr_onlinebcp.md](dfr_onlinebcp.md) — `adp_retrain()` + `dfr_onlinebcp()`: Online Bayesian Change Point — maintains the posterior distribution over the last change point.
- [dfr_greedyks.md](dfr_greedyks.md) — `adp_retrain()` + `dfr_greedyks()`: GreedyKS — constant-memory online one-sample Kolmogorov-Smirnov test.
