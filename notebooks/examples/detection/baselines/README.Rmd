# Baselines — Detection

Reference baselines that define the two extremes of drift signaling: never triggering (`dfr_inactive()`) and always triggering (`dfr_passive()`). They are essential controls when benchmarking real detectors.

- [dfr_inactive.md](dfr_inactive.md) — `dfr_inactive()`: Never reports a drift; establishes the static (no-retraining) baseline.
- [dfr_passive.md](dfr_passive.md) — `dfr_passive()`: Always reports a drift; establishes the unconditional-retraining baseline.
