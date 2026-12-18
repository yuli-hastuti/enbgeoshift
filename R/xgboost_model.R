xgb_grid_names <- c("eta", "max_depth", "min_child_weight", "subsample",
                    "colsample_bytree")

#' Tuning grid for XGBoost
#'
#' @param eta Learning rates.
#' @param max_depth Maximum tree depths.
#' @param min_child_weight Minimum child weights.
#' @param subsample Row subsampling ratios.
#' @param colsample_bytree Column subsampling ratios per tree.
#' @return Data frame.
#' @export
grid_xgb <- function(eta, max_depth, min_child_weight, subsample,
                     colsample_bytree) {
  expand.grid(eta = as.numeric(eta), max_depth = as.numeric(max_depth),
              min_child_weight = as.numeric(min_child_weight),
              subsample = as.numeric(subsample),
              colsample_bytree = as.numeric(colsample_bytree))
}

#' Inner cross-validation table for XGBoost
#'
#' Out-of-fold MSE for every candidate setting, fold and response. A failed
#' setting gets `NA` and a warning.
#'
#' @param x Training predictors.
#' @param Y Training responses.
#' @param folds Fold number of each training row.
#' @param grid Candidate settings from [grid_xgb()].
#' @param nrounds Number of boosting rounds, without early stopping.
#' @param seed_cv Seed for the fits inside cross-validation.
#' @param num_threads Number of threads.
#' @return Data frame: `grid_id`, the setting, `fold`, `response`, `mse`.
#' @export
tune_xgboost <- function(x, Y, folds, grid, nrounds, seed_cv,
                         num_threads = 1) {
  x <- as.matrix(x)
  Y <- as.data.frame(Y)
  test_rows <- split(seq_len(nrow(Y)), folds)
  fold_ids <- names(test_rows)
  out <- list()
  for (j in names(Y)) {
    d <- xgboost::xgb.DMatrix(x, label = Y[[j]])
    for (g in seq_len(nrow(grid))) {
      params <- c(list(objective = "reg:squarederror", nthread = num_threads,
                       seed = seed_cv),
                  as.list(grid[g, , drop = FALSE]))
      mse <- rep(NA_real_, length(fold_ids))
      cv <- tryCatch(
        xgboost::xgb.cv(params = params, data = d, nrounds = nrounds,
                        folds = test_rows, prediction = TRUE, verbose = 0),
        error = function(e) {
          warning("tune_xgboost(): grid row ", g, ", response ", j,
                  " failed: ", conditionMessage(e), call. = FALSE)
          NULL
        }
      )
      if (!is.null(cv)) {
        pred <- as.numeric(cv$cv_predict$pred)
        m <- tapply((Y[[j]] - pred)^2, folds, mean)[fold_ids]
        mse <- as.numeric(m)
      }
      out[[length(out) + 1L]] <- data.frame(
        grid_id = g, grid[g, , drop = FALSE], fold = as.integer(fold_ids),
        response = j, mse = mse, row.names = NULL
      )
    }
  }
  do.call(rbind, out)
}

#' Fit XGBoost with one setting for all responses
#'
#' @inheritParams tune_xgboost
#' @param params Chosen setting plus `nrounds`, as a named list;
#'   `num_threads` is optional (default 1).
#' @param seed Seed for the fit, the same for every response.
#' @return List of `xgb.Booster` fits, one per response; attribute
#'   `"x_names"` holds the predictor names.
#' @export
fit_xgboost <- function(x, Y, params, seed) {
  params <- as.list(params)
  missing_names <- setdiff(c(xgb_grid_names, "nrounds"), names(params))
  if (length(missing_names) > 0L) {
    stop("fit_xgboost(): missing in params: ",
         paste(missing_names, collapse = ", "), call. = FALSE)
  }
  x <- as.matrix(x)
  Y <- as.matrix(Y)
  if (is.null(colnames(Y)) || is.null(colnames(x))) {
    stop("fit_xgboost(): x and Y must have column names.", call. = FALSE)
  }
  num_threads <- if (is.null(params$num_threads)) 1L else params$num_threads
  train_params <- c(list(objective = "reg:squarederror",
                         nthread = num_threads, seed = seed),
                    params[xgb_grid_names])
  fits <- lapply(seq_len(ncol(Y)), function(j) {
    d <- xgboost::xgb.DMatrix(x, label = as.numeric(Y[, j]))
    xgboost::xgb.train(params = train_params, data = d,
                       nrounds = params$nrounds, verbose = 0)
  })
  names(fits) <- colnames(Y)
  attr(fits, "x_names") <- colnames(x)
  fits
}

#' Predict from an XGBoost fit
#'
#' @param fit Object from [fit_xgboost()].
#' @param new_x test predictors
#' @return Numeric matrix
#' @export
predict_xgboost <- function(fit, new_x) {
  new_x <- as.matrix(new_x)
  x_names <- attr(fit, "x_names")
  missing_cols <- setdiff(x_names, colnames(new_x))
  if (length(missing_cols) > 0L) {
    stop("predict_xgboost(): new_x lacks columns: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  d <- xgboost::xgb.DMatrix(new_x[, x_names, drop = FALSE])
  n <- nrow(new_x)
  pred <- vapply(fit, function(model) as.numeric(stats::predict(model, d)),
                 numeric(n))
  pred <- matrix(pred, nrow = n)
  colnames(pred) <- names(fit)
  pred
}

#' Chosen XGBoost setting as text
#'
#' @param params Named list with the setting.
#' @return One string, items separated by `;`.
#' @export
xgb_theta <- function(params) {
  params <- as.list(params)
  keep <- intersect(c(xgb_grid_names, "nrounds"), names(params))
  paste(keep, unlist(params[keep]), sep = "=", collapse = "; ")
}
