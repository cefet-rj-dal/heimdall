#' @title Less used deleter
#' @description Used as `model_deleter`: returns the slot of the stored concept that was active for
#'  the fewest batches (`qty`).
#' @return A `evt_least_used` object.
#' @export
evt_least_used <- function() {
  obj <- selector()
  class(obj) <- append("evt_least_used", class(obj))
  obj
}

#' @export
select_model.evt_least_used <- function(obj, concept_list, valid_indices = NULL, X = NULL, y = NULL) {
  qtys <- vapply(concept_list, function(cn) cn$qty, numeric(1))
  used <- which(qtys > 0)
  used[which.min(qtys[used])]
}

#' @title Less used deleter (deprecated name)
#' @description Deprecated alias of [evt_least_used()].
#' @return A `evt_least_used` object.
#' @export
slct_less_used <- function() {
  evt_least_used()
}
