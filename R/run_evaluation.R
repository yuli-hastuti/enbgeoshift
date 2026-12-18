#' Methods and their settings from the configuration
#'
#' One entry per method: `fit`, `predict` and `tuned` (`TRUE` if it needs
#' inner folds). Grids are read from `cfg` at run time; random steps use
#' the stage seed plus the split number.
#'
#' @param cfg List of settings, as read from the configuration file.
#' @return A named list, one entry per method.
#' @export
method_registry <- function(cfg) {
  s <- cfg$seeds
  threads <- if (is.null(cfg$num_threads)) 1L else cfg$num_threads
  lambda <- function() {
    lambda_grid(lambda_max = cfg$ridge$lambda_max,
                lambda_min = cfg$ridge$lambda_min,
                n          = cfg$ridge$number_of_lambda)
  }
  need <- function(value, name) {
    if (is.null(value)) stop("Missing setting: ", name, call. = FALSE)
    value
  }
  ranger_entry <- function(grid, fixed) {
    list(
      fit = function(x, y, folds, split) {
        fx <- fixed()
        tab <- tune_ranger(x, y, folds, grid(), fx,
                           seed_cv = s$cv_model_fit + split)
        theta <- c(as.list(select_theta(tab)), fx)
        list(model = fit_ranger(x, y, theta,
                                seed = s$cv_model_final_fit + split),
             tuned = format_ranger_theta(theta), cv = tab)
      },
      predict = function(fit, new_x) predict_ranger(fit$model, new_x),
      tuned = TRUE)
  }
  list(
    ols = list(fit = fit_ols, predict = predict_ols, tuned = FALSE),
    ridge = list(
      fit = function(x, y, folds) {
        lam <- lambda()
        tab <- tune_ridge(x, y, folds, lam)
        chosen <- select_theta(tab)$lambda
        list(model = fit_ridge(x, y, lam, chosen),
             tuned = paste0("lambda=", signif(chosen, 6)), cv = tab)
      },
      predict = function(fit, new_x) predict_ridge(fit$model, new_x),
      tuned = TRUE),
    rf = ranger_entry(
      grid = function() grid_rf(cfg$rf$mtry, cfg$rf$node_size_min),
      fixed = function() {
        list(num.trees = need(cfg$rf$num_trees, "rf$num_trees"),
             splitrule = "variance", oob.error = FALSE, num.threads = threads)
      }),
    et = ranger_entry(
      grid = function() grid_et(cfg$et$mtry, cfg$et$node_size_min,
                                cfg$et$num_random_splits),
      fixed = function() {
        list(num.trees = need(cfg$et$num_trees, "et$num_trees"),
             splitrule = "extratrees", replace = FALSE, sample.fraction = 1,
             oob.error = FALSE, num.threads = threads)
      }),
    xgboost = list(
      fit = function(x, y, folds, split) {
        g <- cfg$xgboost
        grid <- grid_xgb(g$eta, g$max_depth, g$min_child_weight,
                         g$subsample, g$colsample_bytree)
        tab <- tune_xgboost(x, y, folds, grid, nrounds = g$nrounds,
                            seed_cv = s$cv_model_fit + split,
                            num_threads = threads)
        theta <- c(as.list(select_theta(tab)), nrounds = g$nrounds,
                   num_threads = threads)
        list(model = fit_xgboost(x, y, theta,
                                 seed = s$cv_model_final_fit + split),
             tuned = xgb_theta(theta), cv = tab)
      },
      predict = function(fit, new_x) predict_xgboost(fit$model, new_x),
      tuned = TRUE),
    bart = list(
      fit = function(x, y, folds, split) {
        b <- cfg$bart
        grid <- grid_bart(b$sigdf, b$sigquant, b$k)
        fixed <- lapply(bart_fixed_names,
                        function(n) need(b[[n]], paste0("bart$", n)))
        names(fixed) <- bart_fixed_names
        tab <- tune_bart(x, y, folds, grid, fixed,
                         seed_cv = s$cv_model_fit + split)
        theta <- c(as.list(select_theta(tab)), fixed)
        list(model = fit_bart(x, y, theta,
                              seed = s$cv_model_final_fit + split),
             tuned = format_bart_theta(theta), cv = tab)
      },
      predict = function(fit, new_x, split) {
        predict_bart_uncertainty(fit$model, new_x,
                                 level = cfg$bart$interval_level,
                                 seed = s$model_fit_predictive + split)
      },
      tuned = TRUE)
  )
}

#' Run several methods on the same splits and inner folds
#' @noRd
run_methods <- function(x, y, registry, methods, splits, folds,
                        keep_predictions, design = NULL) {
  unknown <- setdiff(methods, names(registry))
  if (length(unknown) > 0) {
    stop("Unknown methods: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  out <- lapply(methods, function(m) {
    spec <- registry[[m]]
    res <- evaluate_splits(x, y, splits, spec$fit, spec$predict,
                           folds = if (spec$tuned) folds else NULL,
                           keep_predictions = TRUE,
                           label = paste(c(m, design), collapse = " / "))
    lapply(res[!vapply(res, is.null, logical(1))],
           function(d) data.frame(method = m, d))
  })
  metrics <- bind_fill(lapply(out, `[[`, "metrics"))
  if (!keep_predictions) return(metrics)
  cv <- Filter(Negate(is.null), lapply(out, `[[`, "cv"))
  list(metrics = metrics,
       predictions = bind_fill(lapply(out, `[[`, "predictions")),
       cv = if (length(cv) > 0L) bind_fill(cv) else NULL)
}

#' Run several methods over repeated random splits
#'
#' @param x Data frame of predictors.
#' @param y Data frame of responses.
#' @param cfg Settings read from the configuration file.
#' @param methods Names of the methods to run, in [method_registry()].
#' @param keep_predictions If `TRUE`, also return predictions and CV tables.
#' @return Metrics with a `method` column, or a list of `metrics`,
#'   `predictions` and `cv`.
#' @export
run_random_evaluation <- function(x, y, cfg, methods = cfg$methods,
                                  keep_predictions = FALSE) {
  splits <- generate_random_splits(
    n          = nrow(x),
    n_runs     = cfg$random_evaluation$number_of_runs,
    train_prop = cfg$random_evaluation$train_proportion,
    seed       = cfg$seeds$random_split_train_test
  )
  folds <- generate_inner_folds(splits, k = cfg$inner_cv$number_of_folds,
                                seed = cfg$seeds$inner_cv_folds)
  run_methods(x, y, method_registry(cfg), methods, splits, folds,
              keep_predictions, design = "random")
}

#' Run several methods in the geometry experiment
#'
#' Geometries are defined by `cfg$data$geometry_variables`; each is held
#' out once, and inner folds hold out one training geometry at a time.
#'
#' @inheritParams run_random_evaluation
#' @return As [run_random_evaluation()]; `split` is the held-out geometry.
#' @export
run_geometry_evaluation <- function(x, y, cfg, methods = cfg$methods,
                                    keep_predictions = TRUE) {
  groups <- generate_geom_groups(x, cfg$data$geometry_variables)
  splits <- generate_group_splits(groups)
  folds <- generate_group_folds(groups, splits)
  run_methods(x, y, method_registry(cfg), methods, splits, folds,
              keep_predictions, design = "geometry")
}

#' Write evaluation results to CSV files
#'
#' @param res Run output for one method.
#' @param dir Output folder; created if needed.
#' @param name File name prefix, usually the method name.
#' @param geometry If `TRUE`, add `held_out_geometry` (the split number).
#' @return Invisibly, the paths of `<name>_all_results.csv`,
#'   `<name>_predictions.csv` and `<name>_cv_mse.csv` (when present).
#' @export
write_evaluation <- function(res, dir, name, geometry = FALSE) {
  if (is.data.frame(res)) res <- list(metrics = res)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  files <- list(all_results = metrics_wide(res$metrics, geometry),
                predictions = res$predictions, cv_mse = res$cv)
  paths <- character(0)
  for (p in names(files)) {
    if (is.null(files[[p]])) next
    path <- file.path(dir, paste0(name, "_", p, ".csv"))
    utils::write.csv(files[[p]], path, row.names = FALSE)
    paths[[p]] <- path
  }
  invisible(paths)
}

#' Metrics in wide format: one row per split, columns rmse_y1, mae_y1, ...
#' @noRd
metrics_wide <- function(metrics, geometry = FALSE) {
  if ("method" %in% names(metrics) && length(unique(metrics$method)) > 1L) {
    stop("write_evaluation(): results must hold one method.", call. = FALSE)
  }
  splits <- sort(unique(metrics$split))
  out <- data.frame(iter = splits)
  if (geometry) out$held_out_geometry <- splits
  for (j in unique(metrics$response)) {
    mj <- metrics[metrics$response == j, , drop = FALSE]
    rows <- match(splits, mj$split)
    for (k in c("rmse", "mae", "r2")) {
      out[[paste0(k, "_", tolower(j))]] <- mj[[k]][rows]
    }
  }
  first <- metrics[match(splits, metrics$split), , drop = FALSE]
  out$n_train <- first$n_train
  out$n_test <- first$n_test
  out$time <- first$time
  out$tuned <- first$tuned
  out
}
