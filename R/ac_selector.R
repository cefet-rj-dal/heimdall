#' @title Selector
#' @description Base class of the selectors. The concept_pool uses a selector in one of two roles:
#'  \describe{
#'    \item{`model_selector`}{`select_model()` returns `list(cl = concept_list, sc = slot)`, with
#'      `sc = 0` when no stored concept fits the current batch (a new concept is created).}
#'    \item{`model_deleter`}{`select_model()` returns the slot to be replaced.}
#'  }
#'  A model selector accepts a stored concept when a statistic between the batch and the concept is
#'  within a limit. The limit is either fixed (a number given by the user) or learned: the quantile
#'  `tol_quantile` of the statistics recorded in the concept's history on the batches that belonged
#'  to it (see `update_concept()` and `concept_pool()`).
#' @return A `selector` object.
#' @import daltoolbox
#' @export
selector <- function() {
  obj <- dal_base()
  class(obj) <- append("selector", class(obj))
  obj
}

#' @title Select a concept
#' @description Generic called by the concept_pool, implemented by each selector with its own evidence.
#'  In the `model_selector` role it chooses, among the stored concepts, the one that fits the
#'  current batch. In the `model_deleter` role it chooses the slot to be replaced, and is called
#'  with `concept_list` only.
#' @param obj A `selector` object.
#' @param concept_list The stored concepts.
#' @param valid_indices Indices of `concept_list` eligible in this call. Missing in the deleter role.
#' @param X Features of the current batch. Missing in the deleter role.
#' @param y Labels of the current batch, `NULL` when no label is available yet (the `check`, before
#'  the prediction). Selectors that use the feature distribution alone ignore it. Missing in the
#'  deleter role.
#' @return In the `model_selector` role, `list(cl = concept_list, sc = slot)`, with `sc = 0` when no
#'  stored concept fits. In the `model_deleter` role, the slot to be replaced.
#' @export
select_model <- function(obj, concept_list, valid_indices, X, y) {
  UseMethod("select_model")
}


# =============================================================================
# Learned limits (shared by all selectors)
# =============================================================================

# Own values a concept needs before its limit stops using the values of all stored concepts.
SLCT_MIN_HISTORY <- 5

# Appends a statistic to the history `key` of the concept (NA is ignored).
slct_history_add <- function(concept, key, value) {
  if (length(value) == 1 && !is.na(value)) concept$history[[key]] <- c(concept$history[[key]], value)
  concept
}

# Limit of concept i: `fixed` when given; otherwise the quantile q of its own history (of all
# stored concepts while it has fewer than SLCT_MIN_HISTORY values). Without any history the limit
# is 0: there is no evidence that the batch belongs to any concept.
slct_history_limit <- function(concept_list, i, key, fixed, q) {
  if (!is.null(fixed)) return(fixed)
  h <- concept_list[[i]]$history[[key]]
  if (length(h) < SLCT_MIN_HISTORY) h <- unlist(lapply(concept_list, function(cn) cn$history[[key]]))
  if (length(h) == 0) return(0)
  as.numeric(quantile(h, q))
}


#' @title Inactive selector
#' @description Never changes the concept: always reactivates the concept in slot 1 (the first and
#'  only one stored).
#' @return A `slct_inactive` object.
#' @export
slct_inactive <- function() {
  obj <- selector()
  class(obj) <- append("slct_inactive", class(obj))
  obj
}

#' @export
select_model.slct_inactive <- function(obj, concept_list, valid_indices, X, y) {
  list(cl = concept_list, sc = 1)
}
