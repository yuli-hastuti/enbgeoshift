#' Grid of penalty values
#'
#' @param lambda_max Largest value.
#' @param lambda_min Smallest value.
#' @param n Number of values, equally spaced on the log scale.
#' @return Decreasing numeric vector of length `n`.
#' @export
lambda_grid <- function(lambda_max, lambda_min, n) {
  stopifnot(lambda_max > lambda_min, lambda_min > 0, n >= 2)
  exp(seq(log(lambda_max), log(lambda_min), length.out = n))
}

#' Inner cross-validation table for ridge regression
#'
#' Out-of-fold MSE for every penalty value, fold and response. Each fold fits
#' the whole penalty path with [glmnet::glmnet()] (`alpha = 0`, standardised
#' predictors, unpenalised intercept).
#'
#' @param x Training predictors.
#' @param Y Training responses.
#' @param folds Fold number of each training row.
#' @param lambda Decreasing penalty values from [lambda_grid()].
#' @return Data frame: grid_id, lambda, fold, response, mse.
#' @export
tune_ridge <- function(x, Y, folds, lambda) {
  x <- as.matrix(x)
  Y <- as.data.frame(Y)
  test_rows <- split(seq_len(nrow(Y)), folds)
  out <- list()
  for (j in names(Y)) {
    for (k in names(test_rows)) {
      te <- test_rows[[k]]
      fit <- glmnet::glmnet(x[-te, , drop = FALSE], Y[[j]][-te], alpha = 0,
                            lambda = lambda)
      pred <- stats::predict(fit, newx = x[te, , drop = FALSE], s = lambda)
      out[[length(out) + 1L]] <- data.frame(
        grid_id = seq_along(lambda), lambda = lambda, fold = as.integer(k),
        response = j, mse = colMeans((Y[[j]][te] - pred)^2), row.names = NULL)
    }
  }
  out <- do.call(rbind, out)
  out[order(out$response, out$grid_id, out$fold), , drop = FALSE]
}

#' Fit ridge regression for every response with one penalty
#'
#' @inheritParams tune_ridge
#' @param chosen Chosen penalty, one of `lambda`.
#' @return List of `glmnet` fits, one per response.
#' @export
fit_ridge <- function(x, Y, lambda, chosen) {
  stopifnot(length(chosen) == 1L, chosen %in% lambda)
  x <- as.matrix(x)
  Y <- as.data.frame(Y)
  fits <- lapply(names(Y), function(j) {
    glmnet::glmnet(x, Y[[j]], alpha = 0, lambda = lambda)
  })
  names(fits) <- names(Y)
  attr(fits, "chosen") <- chosen
  attr(fits, "x_names") <- colnames(x)
  fits
}

#' Predict from a ridge fit
#'
#' @param fit Output of [fit_ridge()].
#' @param new_x test predictors.
#' @return Matrix of predictions.
#' @export
predict_ridge <- function(fit, new_x) {
  new_x <- as.matrix(new_x)[, attr(fit, "x_names"), drop = FALSE]
  pred <- vapply(fit, function(model) {
    as.numeric(stats::predict(model, newx = new_x, s = attr(fit, "chosen")))
  }, numeric(nrow(new_x)))
  matrix(pred, nrow = nrow(new_x), dimnames = list(NULL, names(fit)))
}
