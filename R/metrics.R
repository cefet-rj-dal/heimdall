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

#' @title Aggregate F1 (deprecated name)
#' @description Deprecated alias of [f1_aggregate()], kept for backward compatibility.
#' @param TP True positives, one value per batch.
#' @param FP False positives, one value per batch.
#' @param FN False negatives, one value per batch.
#' @return See [f1_aggregate()].
#' @examples
#' f1_agregado(TP = c(8, 6), FP = c(2, 3), FN = c(5, 4))
#' @export
f1_agregado <- function(TP, FP, FN) {
  f1_aggregate(TP, FP, FN)
}

#' @title F1 Calculator
#' @description Class for the F1 of one batch, `2TP / (2TP + FP + FN)`. It is the metric the
#' `slct_error_metrics()` and `slct_psi_then_error()` selectors use to measure how a stored concept
#' performs on the current batch. The result is `NA` only when the batch has no positive, real or
#' predicted.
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
