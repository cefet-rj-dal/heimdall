# PSI then best selector

The PSI stage (as in
[`slct_psi()`](https://cefet-rj-dal.github.io/heimdall/reference/slct_psi.md))
decides whether the repository covers the current batch: when no stored
concept is within its PSI limit, a new concept is created. Otherwise,
every stored concept predicts the current (labeled) batch and the one
with the highest F1 is selected, whether or not it passed the PSI stage.
Ties, and batches where F1 is undefined, are broken by the smallest
number of errors (FP + FN).

## Usage

``` r
slct_psi_then_best(
  max_psi = NULL,
  tol_quantile = 0.8,
  numerical_cols = NULL,
  n_tiles = 10,
  among = c("all", "approved")
)
```

## Arguments

- max_psi:

  Fixed PSI limit. `NULL` (default): learned (see
  [`slct_psi()`](https://cefet-rj-dal.github.io/heimdall/reference/slct_psi.md)).

- tol_quantile:

  Quantile of the learned PSI limit.

- numerical_cols:

  Names of the numerical features (see
  [`slct_psi()`](https://cefet-rj-dal.github.io/heimdall/reference/slct_psi.md)).

- n_tiles:

  Number of quantile bins of the numerical PSI.

- among:

  Concepts compared by F1: `"all"` (default) every stored concept;
  `"approved"` (used in the experiments) only those accepted by the PSI
  stage.

## Value

A `slct_psi_then_best` object.
