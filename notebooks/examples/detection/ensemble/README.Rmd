# Ensemble & Student-Teacher Detectors — Detection

Detectors that combine multiple drift signals or use a student-teacher paradigm to reduce false alarms and improve sensitivity across heterogeneous drift types. Every example monitors the mean shift (`mv_vct_real_drift`) and the variance shift (`mv_vdp_real_drift`) streams.

- [dfr_crisp.md](dfr_crisp.md) — `dfr_crisp()`: Combines several detectors via logical (`or`/`and`) or fuzzy voting rules.
- [dfr_fedd.md](dfr_fedd.md) — `dfr_fedd()`: Crisp (CEDD) and fuzzy (FEDD) ensemble voting across base detectors.
- [dfr_studd.md](dfr_studd.md) — `dfr_studd()`: STUDD — student-teacher mimicking error for unsupervised concept drift detection.
