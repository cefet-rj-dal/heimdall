# Ensemble, Multi-Criteria & Student-Teacher Detectors — Detection

Detectors that combine multiple drift signals or use a student-teacher paradigm to reduce false alarms and improve sensitivity across heterogeneous drift types.

- [dfr_multi_criteria.md](dfr_multi_criteria.md) — `dfr_multi_criteria()`: Combines several detectors via logical (`or`/`and`) or fuzzy voting rules.
- [dfr_ensemble.md](dfr_ensemble.md) — `dfr_ensemble()`: Crisp (CEDD) and fuzzy (FEDD) ensemble voting across base detectors.
- [dfr_studd.md](dfr_studd.md) — `dfr_studd()`: STUDD — student-teacher mimicking error for unsupervised concept drift detection.
