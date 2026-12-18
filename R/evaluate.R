#' Evaluate a method over the outer splits
#'
#' Computes RMSE, MAE and R2 per response on the test rows of each split.
#'
#' @details `fit_model(x, Y)` also gets `folds` when given, and both functions
#'   get `split` if they have that argument. `fit_model` may return `tuned`
#'   and `cv`; `predict_model(fit, new_x)` returns a matrix (rows x
#'   responses) or a long data frame with `response` and `pred`.
#'
#' @param x Predictors, all rows.
#' @param Y Responses, all rows, one named column each.
#' @param splits Training row numbers for each outer split.
#' @param fit_model Fitting function; see Details.
#' @param predict_model Prediction function; see Details.
#' @param folds `NULL`, or the inner fold of each training row, per split.
#' @param keep_predictions If `TRUE`, also return predictions and CV tables.
#' @param label Progress label; `NULL` for no progress line.
#' @return Metrics per split and response, or a list with `metrics`,
#'   `predictions` and `cv` when `keep_predictions = TRUE`.
#' @export
evaluate_splits <- function(x, Y, splits, fit_model, predict_model,
                            folds = NULL, keep_predictions = FALSE,
                            label = NULL) {
  Y <- as.data.frame(Y)
  stopifnot(nrow(x) == nrow(Y), !is.null(names(Y)),
            is.null(folds) || length(folds) == length(splits))
  fit_split <- "split" %in% names(formals(fit_model))
  pass_split <- "split" %in% names(formals(predict_model))
  metrics <- list()
  predictions <- list()
  cv_tables <- list()
  for (r in seq_along(splits)) {
    train <- splits[[r]]
    test <- setdiff(seq_len(nrow(x)), train)
    start <- proc.time()[["elapsed"]]
    x_train <- x[train, , drop = FALSE]
    Y_train <- Y[train, , drop = FALSE]
    fit_args <- list(x_train, Y_train)
    if (!is.null(folds)) fit_args$folds <- folds[[r]]
    if (fit_split) fit_args$split <- r
    fit <- do.call(fit_model, fit_args)
    x_test <- x[test, , drop = FALSE]
    out <- if (pass_split) {
      predict_model(fit, x_test, split = r)
    } else {
      predict_model(fit, x_test)
    }
    out <- as_long_prediction(out, names(Y), length(test))
    time <- proc.time()[["elapsed"]] - start
    tuned <- if (is.list(fit) && !is.null(fit$tuned))
      fit$tuned else NA_character_
    if (is.list(fit) && !is.null(fit$cv)) {
      cv_tables[[length(cv_tables) + 1L]] <- data.frame(split = r, fit$cv)
    }
    for (j in names(Y)) {
      o <- out[out$response == j, , drop = FALSE]
      y_test <- Y[[j]][test]
      metrics[[length(metrics) + 1L]] <- data.frame(
        split = r, response = j, n_train = length(train), n_test = length(test),
        rmse = rmse(y_test, o$pred), mae = mae(y_test, o$pred),
        r2 = r2(y_test, o$pred), time = time, tuned = tuned
      )
      predictions[[length(predictions) + 1L]] <- data.frame(
        split = r, row_id = test, y = y_test, o, row.names = NULL
      )
    }
    if (!is.null(label)) {
      cat("\r\033[32m", label, ": ",
          round(100 * r / length(splits)), "%\033[0m",
          if (r == length(splits)) "\n", sep = "")
    }
  }
  metrics <- do.call(rbind, metrics)
  if (!keep_predictions) return(metrics)
  list(metrics = metrics, predictions = do.call(rbind, predictions),
       cv = if (length(cv_tables) > 0L) do.call(rbind, cv_tables) else NULL)
}

#' Turn a prediction matrix into one row per test row and response
#' @noRd
as_long_prediction <- function(out, responses, n_test) {
  if (is.data.frame(out)) {
    stopifnot(all(c("response", "pred") %in% names(out)),
              nrow(out) == n_test * length(responses))
    return(out)
  }
  out <- as.matrix(out)
  stopifnot(nrow(out) == n_test, all(responses %in% colnames(out)))
  data.frame(response = rep(responses, each = n_test),
             pred = as.numeric(out[, responses, drop = FALSE]))
}

#' Stack data frames, filling missing columns with NA
#' @noRd
bind_fill <- function(dfs) {
  cols <- unique(unlist(lapply(dfs, names)))
  dfs <- lapply(dfs, function(d) {
    for (cl in setdiff(cols, names(d))) d[[cl]] <- NA
    d[cols]
  })
  do.call(rbind, dfs)
}
