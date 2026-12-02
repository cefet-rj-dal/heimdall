# Baselines — Online Prediction

Static (`dfr_inactive()`) and always-retrain (`dfr_passive()`) baselines inside `adp_retrain()`. Use them as lower and upper retraining-cost references when evaluating active drift detectors.

- [dfr_inactive.md](dfr_inactive.md) — `adp_retrain()` + `dfr_inactive()`: Never reports a drift; establishes the static (no-retraining) baseline.
- [dfr_passive.md](dfr_passive.md) — `adp_retrain()` + `dfr_passive()`: Always reports a drift; establishes the unconditional-retraining baseline.
