#' Tuning grid for the random forest
#'
#' @param mtry Values of `mtry`.
#' @param node_size_min Minimum node sizes.
#' @return Data frame.
#' @export
grid_rf <- function(mtry, node_size_min) {
  expand.grid(mtry = as.integer(mtry),
              min.node.size = as.integer(node_size_min))
}

#' Tuning grid for Extra Trees
#'
#' @inheritParams grid_rf
#' @param num_random_splits Numbers of random cut points per predictor.
#' @return Data frame.
#' @export
grid_et <- function(mtry, node_size_min, num_random_splits) {
  expand.grid(mtry = as.integer(mtry),
              min.node.size = as.integer(node_size_min),
              num.random.splits = as.integer(num_random_splits))
}

#' Inner cross-validation table for a ranger forest
#'
#' Out-of-fold MSE for every candidate setting, fold and response. A failed
#' setting gets `NA` and a warning.
#'
#' @param x Training predictors.
#' @param Y Training responses.
#' @param folds Fold number of each training row.
#' @param grid Candidate settings from [grid_rf()] or [grid_et()].
#' @param fixed Fixed [ranger::ranger()] arguments, e.g. `num.trees`.
#' @param seed_cv Seed for the fits inside cross-validation.
#' @return Data frame: `grid_id`, the setting, `fold`, `response`, `mse`.
#' @export
tune_ranger <- function(x, Y, folds, grid, fixed, seed_cv) {
  x <- as.data.frame(x)
  Y <- as.data.frame(Y)
  test_rows <- split(seq_len(nrow(Y)), folds)
  out <- list()
  for (j in names(Y)) {
    for (g in seq_len(nrow(grid))) {
      params <- c(as.list(grid[g, , drop = FALSE]), fixed)
      mse <- tryCatch(
        vapply(test_rows, function(te) {
          fit <- ranger_call(x[-te, , drop = FALSE], Y[[j]][-te], params,
                             seed_cv)
          pred <- stats::predict(fit, data = x[te, , drop = FALSE])$predictions
          mean((Y[[j]][te] - pred)^2)
        }, numeric(1)),
        error = function(e) {
          warning("tune_ranger(): grid row ", g, ", response ", j, " failed: ",
                  conditionMessage(e), call. = FALSE)
          rep(NA_real_, length(test_rows))
        })
      out[[length(out) + 1L]] <- data.frame(
        grid_id = g, grid[rep(g, length(test_rows)), , drop = FALSE],
        fold = as.integer(names(test_rows)), response = j, mse = mse,
        row.names = NULL)
    }
  }
  do.call(rbind, out)
}

#' Fit a ranger forest for every response with one setting
#'
#' @inheritParams tune_ranger
#' @param params Chosen setting plus the fixed arguments, as a named list.
#' @param seed Seed for the fit, the same for every response.
#' @return List of `ranger` fits, one per response.
#' @export
fit_ranger <- function(x, Y, params, seed) {
  x <- as.data.frame(x)
  Y <- as.data.frame(Y)
  fits <- lapply(names(Y), function(j) ranger_call(x, Y[[j]], params, seed))
  names(fits) <- names(Y)
  fits
}

#' Predict from a ranger fit
#'
#' @param fit Output of [fit_ranger()].
#' @param new_x Test predictors.
#' @return Matrix of predictions, one column per response.
#' @export
predict_ranger <- function(fit, new_x) {
  new_x <- as.data.frame(new_x)
  pred <- vapply(fit, function(model) {
    as.numeric(stats::predict(model, data = new_x)$predictions)
  }, numeric(nrow(new_x)))
  matrix(pred, nrow = nrow(new_x), dimnames = list(NULL, names(fit)))
}

#' Chosen ranger setting as text
#'
#' @param params Named list with the setting.
#' @return One string, items separated by `;`.
#' @export
format_ranger_theta <- function(params) {
  params <- as.list(params)
  keep <- intersect(c("mtry", "min.node.size", "num.random.splits",
                      "num.trees", "splitrule"), names(params))
  paste(keep, unlist(params[keep]), sep = "=", collapse = "; ")
}

#' One call to ranger::ranger() with a setting
#' @noRd
ranger_call <- function(x, y, params, seed) {
  do.call(ranger::ranger, c(list(x = x, y = y, seed = seed), params))
}
