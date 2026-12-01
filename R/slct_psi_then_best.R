#' @title PSI then best selector
#' @description The PSI stage (as in [slct_psi()]) decides whether the repository covers the current
#'  batch: when no stored concept is within its PSI limit, a new concept is created. Otherwise,
#'  every stored concept predicts the current (labeled) batch and the one with the highest F1 is
#'  selected, whether or not it passed the PSI stage. Ties, and batches where F1 is undefined, are
#'  broken by the smallest number of errors (FP + FN).
#' @param max_psi Fixed PSI limit. `NULL` (default): learned (see [slct_psi()]).
#' @param tol_quantile Quantile of the learned PSI limit.
#' @param numerical_cols Names of the numerical features (see [slct_psi()]).
#' @param n_tiles Number of quantile bins of the numerical PSI.
#' @param among Concepts compared by F1: `"all"` (default) every stored concept;
#'  `"approved"` (used in the experiments) only those accepted by the PSI stage.
#' @return A `slct_psi_then_best` object.
#' @export
slct_psi_then_best <- function(max_psi = NULL, tol_quantile = 0.8, numerical_cols = NULL, n_tiles = 10,
                               among = c("all", "approved")) {
  obj <- selector()
  obj$psi <- slct_psi(max_psi, tol_quantile, numerical_cols, n_tiles)
  obj$among <- match.arg(among)
  class(obj) <- append("slct_psi_then_best", class(obj))
  obj
}

#' @export
select_model.slct_psi_then_best <- function(obj, concept_list, valid_indices, X, y) {
  approved <- slct_psi_rank(obj$psi, concept_list, valid_indices, X)
  if (length(approved) == 0) return(list(cl = concept_list, sc = 0))
  
  truth <- y[, 1]
  truth <- if (is.factor(truth)) as.character(truth) == "TRUE" else as.logical(truth)
  cand <- if (identical(obj$among, "approved")) approved else valid_indices
  f1 <- err <- rep(NA_real_, length(cand))
  for (k in seq_along(cand)) {
    cn <- concept_list[[cand[k]]]
    if (is.null(cn$model)) next
    pred <- predict(cn$model, remind_preprocess(cn, X))[, 2] > cn$th
    TP <- sum(pred & truth); FP <- sum(pred & !truth); FN <- sum(!pred & truth)
    f1[k] <- if (2 * TP + FP + FN > 0) 2 * TP / (2 * TP + FP + FN) else -1
    err[k] <- FP + FN
  }
  
  ok <- !is.na(err)
  if (!any(ok)) return(list(cl = concept_list, sc = approved[1]))
  best <- cand[ok][order(-f1[ok], err[ok])[1]]
  list(cl = concept_list, sc = best)
}

#' @export
update_concept.slct_psi_then_best <- function(obj, concept, X, y, ...) {
  update_concept(obj$psi, concept, X, y, ...)
}

#' @export
init_history.slct_psi_then_best <- function(obj, concept, block_size, ...) {
  init_history(obj$psi, concept, block_size)
}
