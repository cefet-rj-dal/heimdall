#' @title Metrics from a confusion matrix
#' @description Metrics of a batch from the counts of its confusion matrix, vectorised over
#' batches. A metric whose denominator is zero comes back as `NA`.
#' @param TP True positives, one value per batch.
#' @param FP False positives, one value per batch.
#' @param TN True negatives, one value per batch.
#' @param FN False negatives, one value per batch.
#' @return A list with `accuracy`, `precision`, `recall` and `f1`, one value per batch.
#' @examples
#' cm_metrics(TP = 8, FP = 2, TN = 85, FN = 5)
#' @export
cm_metrics <- function(TP, FP, TN, FN) {
  precision <- ifelse(TP + FP > 0, TP / (TP + FP), NA_real_)
  recall    <- ifelse(TP + FN > 0, TP / (TP + FN), NA_real_)
  list(
    accuracy  = (TP + TN) / (TP + TN + FP + FN),
    precision = precision,
    recall    = recall,
    f1        = ifelse(!is.na(precision) & !is.na(recall) & precision + recall > 0,
                       2 * precision * recall / (precision + recall), NA_real_)
  )
}

#' @title Aggregate F1
#' @description Sums the confusion matrices of several batches and computes the F1 once. Batches
#' therefore weigh by their number of positives, not equally, which is how the F1 of a scenario is
#' reported.
#' @param TP True positives, one value per batch.
#' @param FP False positives, one value per batch.
#' @param FN False negatives, one value per batch.
#' @return The aggregate F1, or `NA` when no batch has a positive, real or predicted.
#' @examples
#' f1_aggregate(TP = c(8, 6), FP = c(2, 3), FN = c(5, 4))
#' @export
f1_aggregate <- function(TP, FP, FN) {
  den <- 2 * sum(TP) + sum(FP) + sum(FN)
  if (den > 0) 2 * sum(TP) / den else NA_real_
}

#' @title F1 Calculator
#' @description Class for the F1 of one batch, `2TP / (2TP + FP + FN)`. Pass it as the `metric` of
#' `slct_error_metrics()` or `slct_psi_then_error()` (whose own default is `mt_accuracy()`) to score a
#' stored concept by F1 on the current batch; this is the metric REMIND uses for its error-based and
#' hybrid selectors.
#'
#' It differs from `mt_fscore(f = 1)` only at the edges: both give the same value when defined, but
#' `mt_f1` returns `0` when the batch has positives yet the concept gets them all wrong (`TP = 0`,
#' `FP + FN > 0`), and `NA` only when the batch has no positive at all (real or predicted), while
#' `mt_fscore()` returns `NA` whenever precision or recall is undefined. A selector must penalise an
#' all-wrong concept (score `0`), not skip it (`NA`), so `mt_f1` is the right metric there — which is
#' why both exist.
#' @return Metric object
#' @examples
#' library(daltoolbox)
#' obj <- mt_f1()
#' evaluate(obj, c(TRUE, FALSE, TRUE), c(TRUE, TRUE, TRUE))
#' @export
mt_f1 <- function() {
  obj <- metric()
  class(obj) <- append("mt_f1", class(obj))
  obj
}

#' @export
evaluate.mt_f1 <- function(obj, y_pred, y_true, ...) {
  y_pred <- as.logical(y_pred); y_true <- as.logical(y_true)
  TP <- sum(y_pred & y_true, na.rm = TRUE)
  FP <- sum(y_pred & !y_true, na.rm = TRUE)
  FN <- sum(!y_pred & y_true, na.rm = TRUE)
  d <- 2 * TP + FP + FN
  if (d == 0) NA_real_ else 2 * TP / d
}
