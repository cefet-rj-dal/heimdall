#' @title Redundant deleter
#' @description Used as `model_deleter`: finds the pair of stored concepts whose memories are the
#'  most similar (smallest PSI) and returns the slot of the less used of the two, so the repository
#'  keeps one representative of each regime. Concepts active for fewer than `min_qty` batches are
#'  protected. With fewer than two eligible concepts, behaves as [evt_least_used()].
#' @param numerical_cols Names of the numerical features (see [slct_psi()]).
#' @param n_tiles Number of quantile bins of the numerical PSI.
#' @param min_qty Minimum number of active batches for a concept to be eligible for removal.
#' @return A `evt_redundant` object.
#' @export
evt_redundant <- function(numerical_cols = NULL, n_tiles = 10, min_qty = 5) {
  obj <- selector()
  obj$numerical_cols <- numerical_cols
  obj$n_tiles <- n_tiles
  obj$min_qty <- min_qty
  class(obj) <- append("evt_redundant", class(obj))
  obj
}

#' @export
select_model.evt_redundant <- function(obj, concept_list, valid_indices = NULL, X = NULL, y = NULL) {
  qtys <- vapply(concept_list, function(cn) cn$qty, numeric(1))
  elig <- which(qtys >= obj$min_qty & vapply(concept_list, function(cn) NROW(cn$memory$X) > 0, logical(1)))
  
  if (length(elig) < 2) return(select_model(evt_least_used(), concept_list))
  
  best_psi <- Inf
  pair <- NULL
  for (a in seq_len(length(elig) - 1)) {
    for (b in (a + 1):length(elig)) {
      i <- elig[a]; j <- elig[b]
      p <- slct_psi_mean(concept_list[[i]]$memory$X, concept_list[[j]]$memory$X, obj$numerical_cols, obj$n_tiles)
      if (!is.na(p) && p < best_psi) {
        best_psi <- p
        pair <- c(i, j)
      }
    }
  }
  
  if (is.null(pair)) return(select_model(evt_least_used(), concept_list))
  pair[which.min(qtys[pair])]
}

#' @title Redundant deleter (deprecated name)
#' @description Deprecated alias of [evt_redundant()].
#' @param numerical_cols Names of the numerical features (see [slct_psi()]).
#' @param n_tiles Number of quantile bins of the numerical PSI.
#' @param min_qty Minimum number of active batches for a concept to be eligible for removal.
#' @return A `evt_redundant` object.
#' @export
slct_redundant <- function(numerical_cols = NULL, n_tiles = 10, min_qty = 5) {
  evt_redundant(numerical_cols = numerical_cols, n_tiles = n_tiles, min_qty = min_qty)
}
