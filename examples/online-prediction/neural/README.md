# Neural, Deep CPD & OOD Detectors — Online Prediction

Reactive retraining (`adp_retrain()`) driven by neural representation detectors (`dfr_aedd()`, `dfr_padd()`, `dfr_mcd()`). Sequence and OOD detectors (`dfr_indid()`, `dfr_wwaggr()`, `dfr_proton()`) operate on pre-trained embeddings or sequence models and appear under `detection/neural/`.

- [dfr_aedd.md](dfr_aedd.md) — `adp_retrain()` + `dfr_aedd()`: Autoencoder Drift Detection — tracks unsupervised reconstruction error on multivariate inputs.
- [dfr_padd.md](dfr_padd.md) — `adp_retrain()` + `dfr_padd()`: PADD — monitors parallel activations of a random neural network.
- [dfr_mcd.md](dfr_mcd.md) — `adp_retrain()` + `dfr_mcd()`: Maximum Concept Discrepancy — contrastive set-encoder discrepancy between batches.
