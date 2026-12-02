#' @title Metric
#' @description Ancestor class for metric calculation
#' @return Metric object
#' @examples
#' obj <- metric()
#' class(obj)
#' @import daltoolbox
#' @export
metric <- function() {
  obj <- dal_base()
  attr(obj, "class") <- "metric"
  return(obj)
}

#' @title Accuracy Calculator
#' @description Class for accuracy calculation. Binary labels (logical, 0/1 or
#' factors with those labels) are compared by value; other labels are compared
#' as text.
#' @return Metric object
#' @examples
#' library(daltoolbox)
#' obj <- mt_accuracy()
#' evaluate(obj, c(TRUE, FALSE, TRUE), c(TRUE, TRUE, TRUE))
#' @export
mt_accuracy <- function() {
  obj <- metric()
  class(obj) <- append("mt_accuracy", class(obj))
  return(obj)
}

#' @export
evaluate.mt_accuracy <- function(obj, y_pred, y_true, ...) {
  .check_same_length(y_pred, y_true)
  labels <- tryCatch(
    list(pred = .as_binary(y_pred, "y_pred"), true = .as_binary(y_true, "y_true")),
    error = function(e) NULL
  )
  if (is.null(labels)) {
    labels <- list(pred = as.character(unlist(y_pred)), true = as.character(unlist(y_true)))
  }
  return(mean(labels$pred == labels$true, na.rm = TRUE))
}

#' @title Precision Calculator
#' @description Class for precision calculation
#' @return Metric object
#' @examples
#' library(daltoolbox)
#' obj <- mt_precision()
#' evaluate(obj, c(TRUE, FALSE, TRUE), c(TRUE, TRUE, TRUE))
#' @export
mt_precision <- function() {
  obj <- metric()
  class(obj) <- append("mt_precision", class(obj))
  return(obj)
}

#' @export
evaluate.mt_precision <- function(obj, y_pred, y_true, ...) {
  .check_same_length(y_pred, y_true)
  return(.precision(y_true, y_pred))
}

#' @title Recall Calculator
#' @description Class for recall calculation
#' @return Metric object
#' @examples
#' library(daltoolbox)
#' obj <- mt_recall()
#' evaluate(obj, c(TRUE, FALSE, TRUE), c(TRUE, TRUE, TRUE))
#' @export
mt_recall <- function() {
  obj <- metric()
  class(obj) <- append("mt_recall", class(obj))
  return(obj)
}

#' @export
evaluate.mt_recall <- function(obj, y_pred, y_true, ...) {
  .check_same_length(y_pred, y_true)
  return(.recall(y_true, y_pred))
}

#' @title FScore Calculator
#' @description Class for the F-beta score of one batch. `f = 1` (the default) gives the usual F1 score;
#' values below 1 weight precision more heavily and values above 1 weight recall more heavily.
#'
#' It is computed from the confusion-matrix counts,
#' `(1 + f^2) TP / ((1 + f^2) TP + f^2 FN + FP)`, so it returns `0` when the batch has positives yet the
#' prediction gets them all wrong (`TP = 0`, `FP + FN > 0`) and `NA` only when the batch has no positive
#' at all (real or predicted). This is the behaviour needed to score a model in **model selection**:
#' penalise an all-wrong model (score `0`), do not skip it (`NA`). It is the metric the `adp_recurrent()`
#' error-based and hybrid selectors (`slct_error_metrics()`, `slct_psi_then_error()`) use, and it matches
#' the aggregate `f1_aggregate()`.
#' @param f The beta parameter of the F-beta score (a single positive number).
#' @return Metric object
#' @examples
#' library(daltoolbox)
#' obj <- mt_fscore(f = 1)
#' evaluate(obj, c(TRUE, FALSE, TRUE), c(TRUE, TRUE, TRUE))
#' @export
mt_fscore <- function(f = 1) {
  if (!is.numeric(f) || (length(f) != 1L) || is.na(f) || (f <= 0)) {
    stop("f must be a single positive numeric value", call. = FALSE)
  }
  obj <- metric()
  obj$f <- f
  class(obj) <- append("mt_fscore", class(obj))
  return(obj)
}

#' @export
evaluate.mt_fscore <- function(obj, y_pred, y_true, ...) {
  .check_same_length(y_pred, y_true)
  beta <- obj$f
  if (is.null(beta)) {
    beta <- 1
  }

  pred <- .as_binary(y_pred, "y_pred")
  true <- .as_binary(y_true, "y_true")

  tp <- sum(pred & true, na.rm = TRUE)
  fp <- sum(pred & !true, na.rm = TRUE)
  fn <- sum(!pred & true, na.rm = TRUE)

  denominator <- (1 + beta^2) * tp + (beta^2) * fn + fp
  if (denominator == 0) {
    return(NA_real_)
  }

  return((1 + beta^2) * tp / denominator)
}

#' @title ROC AUC Calculator
#' @description Class for ROC AUC calculation
#' @return Metric object
#' @examples
#' library(daltoolbox)
#' obj <- mt_rocauc()
#' evaluate(obj, c(0.9, 0.2, 0.8, 0.1), factor(c(TRUE, TRUE, FALSE, FALSE)))
#' @export
mt_rocauc <- function() {
  obj <- metric()
  class(obj) <- append("mt_rocauc", class(obj))
  return(obj)
}

#' @importFrom pROC auc
#' @export
evaluate.mt_rocauc <- function(obj, y_pred, y_true, ...) {
  .check_same_length(y_pred, y_true)

  pred_values <- as.numeric(unlist(y_pred, use.names = FALSE))
  true_values <- unlist(y_true, use.names = FALSE)

  missing <- is.na(pred_values) | is.na(true_values)
  if (any(missing)) {
    warning(sprintf("mt_rocauc: %d observations with missing values were removed.", sum(missing)))
    pred_values <- pred_values[!missing]
    true_values <- true_values[!missing]
  }

  if ((length(unique(true_values)) < 2) || (length(unique(pred_values)) < 2)) {
    warning("mt_rocauc: ROC AUC is undefined when the observed or the predicted values are constant. Returning NA.")
    return(NA_real_)
  }

  lv <- levels(true_values)
  if (is.null(lv)) {
    lv <- levels(as.factor(true_values))
  }

  rocauc <- pROC::auc(pROC::roc(true_values, pred_values, levels = lv, direction = "<", quiet = TRUE))

  return(as.numeric(rocauc))
}
