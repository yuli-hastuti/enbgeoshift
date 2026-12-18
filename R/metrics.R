#' Sum of squared errors
#'
#' @param y Observed values.
#' @param yhat Predicted values.
#' @return A single number.
#' @export
sse <- function(y, yhat) {
  stopifnot(length(y) == length(yhat),
            length(y) > 0,
            !anyNA(y),
            !anyNA(yhat))
  sum((y - yhat)^2)
}

#' Root mean squared error
#'
#' @inheritParams sse
#' @return A single number.
#' @export
rmse <- function(y, yhat) sqrt(sse(y, yhat) / length(y))

#' Mean absolute error
#'
#' @inheritParams sse
#' @return A single number.
#' @export
mae <- function(y, yhat) {
  stopifnot(length(y) == length(yhat),
            length(y) > 0,
            !anyNA(y),
            !anyNA(yhat))
  mean(abs(y - yhat))
}

#' Coefficient of determination
#'
#' Computed as 1 - SSE / SST, with SST around the mean of `y`.
#'
#' @inheritParams sse
#' @return A single number.
#' @export
r2 <- function(y, yhat) {
  e <- sse(y, yhat)
  sst <- sum((y - mean(y))^2)
  if (sst == 0) return(NA_real_)
  1 - e / sst
}
