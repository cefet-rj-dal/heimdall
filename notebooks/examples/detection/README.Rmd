# Drift Detection Examples

Standalone drift detection examples where each detector monitors a data stream directly via `update_state()` and `fit()`.

Detectors are organized into five semantic families based on the signal they monitor and the modeling paradigm they use:

- [Baselines](baselines/README.md) — `dfr_inactive()` and `dfr_passive()` reference controls.
- [Error-Based Detectors](error-based/README.md) — supervised monitoring of binary error streams for **real concept drift**.
- [Univariate Distribution Detectors](univariate/README.md) — unsupervised monitoring of a single numeric stream for **virtual drift**.
- [Multivariate & Structural Detectors](multivariate/README.md) — joint distribution, spatial occupancy, correlation-shift, and neural (autoencoder, random-network, contrastive and deep change-point) detectors.
- [Ensemble & Student-Teacher](ensemble/README.md) — combined decision rules and student-teacher drift detection.
