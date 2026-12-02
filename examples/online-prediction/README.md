# Online Prediction Examples

Adaptive classification examples using `adp_retrain()`, where a detector monitors the incoming stream or prediction error and triggers reactive retraining whenever drift is detected.

The subfolders mirror the exact same detector families used in [Drift Detection](../detection/README.md):

- [Baselines](baselines/README.md) — static (`dfr_inactive()`) and always-retrain (`dfr_passive()`) reference workflows.
- [Error-Based Detectors](error-based/README.md) — reactive retraining driven by supervised error-rate monitors.
- [Univariate Distribution Detectors](univariate/README.md) — reactive retraining driven by univariate feature shifts.
- [Multivariate & Structural Detectors](multivariate/README.md) — reactive retraining driven by multivariate distribution tests.
- [Neural Detectors](neural/README.md) — reactive retraining driven by `dfr_aedd()`, `dfr_padd()`, and `dfr_mcd()`.
- [Ensemble & Multi-Criteria](ensemble/README.md) — reactive retraining driven by `dfr_multi_criteria()`.
