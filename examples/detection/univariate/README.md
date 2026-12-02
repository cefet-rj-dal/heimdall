# Univariate Distribution Detectors (Virtual Drift) — Detection

Unsupervised detectors that monitor a single numeric stream or feature $P(x)$ without requiring ground-truth labels, catching shifts in location, scale, or overall distribution shape.

- [dfr_adwin.md](dfr_adwin.md) — `dfr_adwin()`: Adaptive Windowing — dynamically resizes a sliding window when sub-window means diverge.
- [dfr_page_hinkley.md](dfr_page_hinkley.md) — `dfr_page_hinkley()`: Page-Hinkley Test — classic sequential cumulative test for abrupt mean shifts.
- [dfr_kswin.md](dfr_kswin.md) — `dfr_kswin()`: KSWIN — sliding-window two-sample Kolmogorov-Smirnov test.
- [dfr_lbdd.md](dfr_lbdd.md) — `dfr_lbdd()`: Levene-Based Drift Detection — monitors changes in spread (variance) across windows.
- [dfr_mcdd.md](dfr_mcdd.md) — `dfr_mcdd()`: Mann-Whitney / Location Drift Detection — monitors shifts in distribution location.
- [dfr_onlinebcp.md](dfr_onlinebcp.md) — `dfr_onlinebcp()`: Online Bayesian Change Point — maintains the posterior distribution over the last change point.
- [dfr_greedyks.md](dfr_greedyks.md) — `dfr_greedyks()`: GreedyKS — constant-memory online one-sample Kolmogorov-Smirnov test.
