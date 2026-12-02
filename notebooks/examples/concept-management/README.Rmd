# Concept Management Examples

Recurrent concept adaptation with `adp_recurrent()`, which maintains a pool of previously learned models (`concept_pool()`) so that returning regimes (`A -> B -> A`) can be recognized and reused instead of retrained from scratch.

- [recurrent_concepts.md](recurrent_concepts.md) — `adp_recurrent()` / `recurrent_incremental()`: compares concept pool reuse (REMIND-I) against `adapt_incremental()` across recurring regimes.
