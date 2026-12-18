# The setting is chosen by select_theta() in tuning.R.

bart_grid_names <- c("k", "sigdf", "sigquant")
bart_fixed_names <- c("ntree", "nskip", "ndpost", "nchain", "base", "power",
                      "nthread")

#' Tuning grid for BART
#'
#' Each (`sigdf`, `sigquant`) pair is crossed with every value of `k`.
#'
#' @param sigdf Degrees of freedom of the sigma prior.
#' @param sigquant Quantile of the sigma prior, paired with `sigdf`.
#' @param k Values of k for the leaf prior.
#' @return Data frame
#' @export
grid_bart <- function(sigdf, sigquant, k) {
  stopifnot(length(sigdf) == length(sigquant))
  g <- expand.grid(pair = seq_along(sigdf), k = as.numeric(k))
  data.frame(k = g$k, sigdf = as.numeric(sigdf)[g$pair],
             sigquant = as.numeric(sigquant)[g$pair])
}

#' Inner cross-validation for BART
#'
#' MSE on each held-out fold, using the posterior mean of f(x).
#' A failed setting gets NA and a warning.

#'
#' @param x Training predictors.
#' @param Y Training responses.
#' @param folds Inner fold of each training row.
#' @param grid Settings to try, from [grid_bart()].
#' @param fixed Settings that are not tuned.
#' @param seed_cv Seed for the fits inside the inner CV.
#' @return Data frame: grid_id, the setting, fold, response, mse.
#' @export
tune_bart <- function(x, Y, folds, grid, fixed, seed_cv) {
  x <- as.data.frame(x)
  Y <- as.data.frame(Y)
  test_rows <- split(seq_len(nrow(Y)), folds)
  out <- list()
  for (j in names(Y)) {
    for (g in seq_len(nrow(grid))) {
      params <- c(as.list(grid[g, , drop = FALSE]), fixed)
      mse <- tryCatch(
        vapply(test_rows, function(te) {
          fit <- bart_call(x[-te, , drop = FALSE], Y[[j]][-te], params,
                           seed_cv, x_test = x[te, , drop = FALSE])
          mean((Y[[j]][te] - fit$yhat.test.mean)^2)
        }, numeric(1)),
        error = function(e) {
          warning("tune_bart(): grid row ", g, ", response ", j, " failed: ",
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

#' Fit BART
#'
#' @inheritParams tune_bart
#' @param params Chosen setting plus the fixed settings, as a named list.
#' @param seed Seed for the fit, the same for every response.
#' @return List of `bart` fits, one per response.
#' @export
fit_bart <- function(x, Y, params, seed) {
  params <- as.list(params)
  missing_names <- setdiff(c(bart_grid_names, bart_fixed_names), names(params))
  if (length(missing_names) > 0L) {
    stop("fit_bart(): missing in params: ",
         paste(missing_names, collapse = ", "), call. = FALSE)
  }
  x <- as.data.frame(x)
  Y <- as.data.frame(Y)
  fits <- lapply(names(Y), function(j) {
    bart_call(x, Y[[j]], params, seed, keeptrees = TRUE)
  })
  names(fits) <- names(Y)
  attr(fits, "x_names") <- names(x)
  fits
}

#' Predict from a BART fit with uncertainty
#'
#' `pred` and the interval use the posterior predictive draws;
#' `pred_f` and `sd_f` use the draws of f(x). `sd_ppd^2` is about
#' `sd_f^2 + sigma^2`.
#'
#' @param fit Output of [fit_bart()].
#' @param new_x Test predictors.
#' @param level Interval level
#' @param seed Seed for the predictive draws.
#' @return One row per test building and response.
#' @export
predict_bart_uncertainty <- function(fit, new_x, level, seed) {
  stopifnot(level > 0, level < 1)
  new_x <- bart_new_x(fit, new_x)
  a <- (1 - level) / 2
  withr::with_seed(seed, {
    out <- lapply(names(fit), function(j) {
      f_draws <- stats::predict(fit[[j]], newdata = new_x, type = "ev")
      y_draws <- stats::predict(fit[[j]], newdata = new_x, type = "ppd")
      data.frame(
        response = j,
        pred     = colMeans(y_draws),
        pred_f   = colMeans(f_draws),
        sd_f     = apply(f_draws, 2, stats::sd),
        sigma    = sqrt(mean(fit[[j]]$sigma^2)),
        sd_ppd   = apply(y_draws, 2, stats::sd),
        lower    = apply(y_draws, 2, stats::quantile, probs = a,
                         names = FALSE),
        upper    = apply(y_draws, 2, stats::quantile, probs = 1 - a,
                         names = FALSE),
        row.names = NULL)
    })
  })
  do.call(rbind, out)
}

#' Chosen BART setting as text
#'
#' @param params Named list with the setting.
#' @return One string
#' @export
format_bart_theta <- function(params) {
  params <- as.list(params)
  keep <- intersect(c(bart_grid_names, "ntree", "base", "power"), names(params))
  paste(keep, unlist(params[keep]), sep = "=", collapse = "; ")
}

#' One call to dbarts::bart() with a setting
#' @noRd
bart_call <- function(x, y, params, seed, x_test = NULL, keeptrees = FALSE) {
  args <- list(x.train = x, y.train = y, ntree = as.integer(params$ntree),
               nskip = as.integer(params$nskip),
               ndpost = as.integer(params$ndpost),
               nchain = as.integer(params$nchain),
               nthread = as.integer(params$nthread),
               k = as.numeric(params$k), sigdf = as.numeric(params$sigdf),
               sigquant = as.numeric(params$sigquant),
               base = as.numeric(params$base), power = as.numeric(params$power),
               keeptrees = keeptrees, seed = seed, verbose = FALSE)
  if (!is.null(x_test)) args$x.test <- x_test
  do.call(dbarts::bart, args)
}

#' Test predictors in the column order of the fit
#' @noRd
bart_new_x <- function(fit, new_x) {
  new_x <- as.data.frame(new_x)
  x_names <- attr(fit, "x_names")
  missing_cols <- setdiff(x_names, names(new_x))
  if (length(missing_cols) > 0L) {
    stop("BART prediction: new_x lacks columns: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  new_x[, x_names, drop = FALSE]
}
