#' Fit OLS linear regression
#'
#' Linear model with intercept and main effects. One `lm()`.
#'
#' @param x Training predictors.
#' @param Y Training responses.
#' @return An `mlm` object from [stats::lm()].
#' @export
fit_ols <- function(x, Y) {
  Y <- as.matrix(Y)
  if (is.null(colnames(Y))) {
    stop("fit_ols(): Y must have column names.", call. = FALSE)
  }
  stats::lm(Y ~ ., data = as.data.frame(x))
}

#' Predict from an OLS fit
#'
#' @param fit Output of [fit_ols()].
#' @param new_x test predictors.
#' @return Matrix of predictions, one column per response.
#' @export
predict_ols <- function(fit, new_x) {
  pred <- stats::predict(fit, newdata = as.data.frame(new_x))
  matrix(pred, nrow = nrow(new_x),
         dimnames = list(NULL, colnames(fit$coefficients)))
}
