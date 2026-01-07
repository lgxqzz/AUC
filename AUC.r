### Utilities for creating AUC figures -------------------------------------------------------
#
# Example usage:
#   out_train_4 <- out_function("GI", "HEA", info.heat, score = "frag_mean", Diagnosis_column = "Cat.2")

#' Format AUC confidence interval text
#'
#' @param ci Numeric vector of length three containing the lower bound, AUC, and
#'   upper bound values.
#' @param digits Number of decimal places to display.
#'
#' @return Character string such as "85.2% (95% CI, 80.1-90.0)".
format_auc_ci <- function(ci, digits = 1) {
  stopifnot(length(ci) == 3)

  formatted <- formatC(round(ci, digits), format = "f", digits = digits)
  sprintf("%s%% (95%% CI, %s-%s)", formatted[2], formatted[1], formatted[3])
}

#' Calculate and plot the ROC curve for a pair of outcome classes.
#'
#' @param obj The positive outcome label (e.g. "disease").
#' @param ref The reference or negative outcome label.
#' @param data Data frame containing the prediction scores and outcome labels.
#' @param score Column name containing the numeric prediction score.
#' @param Diagnosis_column Column name containing the outcome labels.
#' @param main Optional plot title. Defaults to "obj_ref" if not supplied.
#'
#' @return A list containing the ROC object and formatted AUC string.
out_function <- function(obj, ref, data, score, Diagnosis_column, main = NULL) {
  data <- subset(data, data[, Diagnosis_column] %in% c(obj, ref))
  data[, Diagnosis_column] <- factor(data[, Diagnosis_column], levels = c(ref, obj))

  out_train <- data.frame(
    score = data[, score],
    True_response = data[, Diagnosis_column]
  )

  if (is.null(main)) {
    main <- paste(obj, ref, sep = "_")
  }

  roc_train <- roc_function(
    data = out_train,
    print.auc = TRUE,
    name = "training_set_final",
    main = main
  )

  list(
    roc_train = roc_train,
    auc_train = format_auc_ci(roc_train$ci)
  )
}

#' Create a ROC object and produce the AUC plot.
#'
#' @param data Two-column data frame with the score and true response.
#' @param print.auc Logical indicating whether the AUC should be printed on the plot.
#' @param name Unused argument retained for backward compatibility.
#' @param main Plot title.
#'
#' @return ROC object from pROC::plot.roc.
roc_function <- function(data, print.auc = TRUE, name, main) {
  plot.roc(
    response = data[, 2],
    predictor = data[, 1],
    cex.main = 2,
    cex.lab = 2,
    cex.axis = 1.5,
    main = main,
    percent = TRUE,
    ci = TRUE,
    print.auc = print.auc,
    print.auc.adj = c(0.5, 2),
    print.auc.cex = 2
  )
}
