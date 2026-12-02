# Multivariate & Structural Detectors — Online Prediction

Reactive retraining (`adp_retrain()`) driven by multivariate distribution and structural detectors across all numeric input features simultaneously.

- [dfr_kldist.md](dfr_kldist.md) — `adp_retrain()` + `dfr_kldist()`: KL-Divergence — binned Kullback-Leibler divergence between reference and recent windows.
- [dfr_psi.md](dfr_psi.md) — `adp_retrain()` + `dfr_psi()`: Population Stability Index — quantile-binned stability index across features.
- [dfr_cosine.md](dfr_cosine.md) — `adp_retrain()` + `dfr_cosine()`: Cosine Similarity — monitors angular drift in high-dimensional feature or embedding vectors.
- [dfr_eikmeans.md](dfr_eikmeans.md) — `adp_retrain()` + `dfr_eikmeans()`: EI-kMeans — equal-intensity k-means partitioning with a chi-square distribution test.
- [dfr_mmqt.md](dfr_mmqt.md) — `adp_retrain()` + `dfr_mmqt()`: MMQT — batch-wise Multimodal QuantTree nonparametric change detection.
- [dfr_iks.md](dfr_iks.md) — `adp_retrain()` + `dfr_iks()`: IKS — incremental two-sample Kolmogorov-Smirnov test backed by a treap.
- [dfr_qts.md](dfr_qts.md) — `adp_retrain()` + `dfr_qts()`: QTS — quadtree spatial occupancy and derivative monitoring for 2D/multivariate streams.
- [dfr_dde.md](dfr_dde.md) — `adp_retrain()` + `dfr_dde()`: DDE — Domino Drift Effect monitoring across correlated feature subsets.
- [dfr_llr2.md](dfr_llr2.md) — `adp_retrain()` + `dfr_llr2()`: LLR2 — semiparametric Bayesian network log-likelihood ratio test.
