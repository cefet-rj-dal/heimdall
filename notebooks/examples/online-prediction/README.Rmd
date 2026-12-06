# Online Prediction Examples

Adaptive classification examples using `adp_retrain()`, where a detector monitors the incoming stream or prediction error and triggers reactive retraining whenever drift is detected. Every example runs on the same two bivariate streams, whose distribution changes at observation 250: a mean shift (`mv_vct_real_drift`) and a variance shift (`mv_vdp_real_drift`). Each one reports the per-batch accuracy over time, the detected drifts, and the number of missing predictions.

The subfolders mirror the exact same detector families used in [Drift Detection](../detection/README.md):

- [Baselines](baselines/README.md) — static (`dfr_inactive()`) and always-retrain (`dfr_passive()`) reference workflows.
- [Error-Based Detectors](error-based/README.md) — reactive retraining driven by supervised error-rate monitors.
- [Univariate Distribution Detectors](univariate/README.md) — reactive retraining driven by univariate feature shifts.
- [Multivariate & Structural Detectors](multivariate/README.md) — reactive retraining driven by multivariate distribution tests and neural detectors (`dfr_aedd()`, `dfr_padd()`, `dfr_mcd()`, `dfr_indid()`, `dfr_wwaggr()`).
- [Ensemble & Student-Teacher](ensemble/README.md) — reactive retraining driven by `dfr_crisp()`, `dfr_fedd()`, and `dfr_studd()`.
