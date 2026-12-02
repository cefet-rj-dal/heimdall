## Submission summary

This is an update of heimdall (version 1.5.0). It incorporates a recurrent-concept
model manager (the `adp_recurrent()` family) and refactors the adaptive-model
layer. The former `stealthy()` was renamed to `adp_retrain()`; see NEWS.md for the
full list of changes, including the breaking ones.

## Test environments

- Local: Windows 11, R 4.5.0 — `R CMD check --as-cran` (see results below).
- TODO before submitting: win-builder (`devtools::check_win_devel()`,
  `check_win_release()`) and mac-builder (`devtools::check_mac_release()`).
- GitHub Actions: R-CMD-check, lint, python-backend, repository-checks, pkgdown.

## R CMD check results

0 errors | 0 warnings | 1 note (local run)

The remaining note is the standard CRAN incoming-feasibility note listing the
maintainer; it is expected for an update. (A transient note about a temporary log
file and a moved URL seen during development have been resolved: the log is in
`.Rbuildignore`, and the `dfr_studd` URL was updated to its current location.)

## Downstream dependencies

TODO: run `revdepcheck::revdep_check()` (there are no known reverse dependencies on
CRAN at the time of writing).
