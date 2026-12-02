# Ensemble, Multi-Criteria & Student-Teacher Detectors — Online Prediction

Reactive retraining (`adp_retrain()`) driven by multi-criteria drift aggregation (`dfr_multi_criteria()`). Standalone ensemble (`dfr_ensemble()`) and student-teacher (`dfr_studd()`) workflows appear under `detection/ensemble/`.

- [dfr_multi_criteria.md](dfr_multi_criteria.md) — `adp_retrain()` + `dfr_multi_criteria()`: Combines several detectors via logical (`or`/`and`) or fuzzy voting rules.
