#' @title Less used deleter
#' @description Used as `model_deleter`: returns the slot of the stored concept that was active for
#'  the fewest batches (`qty`).
#' @return A `slct_less_used` object.
#' @export
slct_less_used <- function() {
  obj <- selector()
  class(obj) <- append("slct_less_used", class(obj))
  obj
}

#' @export
select_model.slct_less_used <- function(obj, concept_list, valid_indices = NULL, X = NULL, y = NULL) {
  qtys <- vapply(concept_list, function(cn) cn$qty, numeric(1))
  used <- which(qtys > 0)
  used[which.min(qtys[used])]
}
