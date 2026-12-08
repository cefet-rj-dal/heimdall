# Ensemble & Student-Teacher Detectors — Detection

Detectors that combine multiple drift signals, use a student-teacher paradigm, or maintain class prototypes to reduce false alarms and improve sensitivity across heterogeneous drift types. Ensemble and student-teacher examples monitor the mean shift (`mv_vct_real_drift`) and the variance shift (`mv_vdp_real_drift`) streams; `dfr_proton()` monitors a 3D embedding-plus-probability stream with an OOD covariate shift.

- [dfr_crisp.md](dfr_crisp.md) — `dfr_crisp()`: Combines several detectors via logical (`or`/`and`) or fuzzy voting rules.
- [dfr_fedd.md](dfr_fedd.md) — `dfr_fedd()`: Crisp (CEDD) and fuzzy (FEDD) ensemble voting across base detectors.
- [dfr_proton.md](dfr_proton.md) — `dfr_proton()`: PROTON — prototype-based test-time online OOD detection for frozen models with embedding spaces.
- [dfr_studd.md](dfr_studd.md) — `dfr_studd()`: STUDD — student-teacher mimicking error for unsupervised concept drift detection.
