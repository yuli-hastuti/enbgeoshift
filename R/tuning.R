#' Choose one setting for all responses
#'
#' Drops settings with any non-finite MSE. The fold RMSE is averaged over
#' responses within each fold, then over folds; the smallest average wins,
#' and ties go to the first setting.
#'
#' @param tab Output of a `tune_*()` function.
#' @return One-row data frame with the chosen grid columns; attribute
#'   `"cv_score"` holds the CV RMSE of every remaining setting.
#' @export
select_theta <- function(tab) {
  needed <- c("grid_id", "fold", "response", "mse")
  missing_cols <- setdiff(needed, names(tab))
  if (length(missing_cols) > 0L) {
    stop("select_theta(): missing columns: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  bad <- unique(tab$grid_id[!is.finite(tab$mse)])
  tab <- tab[!tab$grid_id %in% bad, , drop = FALSE]
  if (nrow(tab) == 0L) {
    stop("select_theta(): every candidate setting failed.", call. = FALSE)
  }
  tab$rmse <- sqrt(tab$mse)
  by_fold <- stats::aggregate(rmse ~ grid_id + fold, data = tab, FUN = mean)
  score <- stats::aggregate(rmse ~ grid_id, data = by_fold, FUN = mean)
  names(score)[2] <- "cv_rmse"
  best_id <- score$grid_id[which.min(score$cv_rmse)]
  grid_cols <- setdiff(names(tab), c(needed, "rmse"))
  theta <- tab[tab$grid_id == best_id, grid_cols,
          drop = FALSE][1, , drop = FALSE]
  rownames(theta) <- NULL
  attr(theta, "cv_score") <- score
  theta
}
