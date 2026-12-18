#' Summarise errors and uncertainty per split
#'
#' A split is one held-out geometry (LOGO) or one random 80/20 split.
#'
#' @param pred The `predictions` element of a `run_*()` result: `method`,
#'   `response`, `split`, `y`, `pred` and, for BART, `sd_f`, `sd_ppd`,
#'   `lower`, `upper`.
#' @return One row per method, response and split: `n`, `rmse`, `bias`
#'   (mean of `pred - y`), `coverage` (share of `y` inside the interval),
#'   `width` (mean interval width), `sd_f` and `sd_ppd` (mean posterior SDs),
#'   `z_mean` and `z_sd` (mean and SD of `z = (y - pred) / sd_ppd`) and
#'   `z_out` (share with `|z| > 1.96`); uncertainty columns are `NA` for
#'   methods without them.
#' @export
summarise_uncertainty <- function(pred) {
  needed <- c("method", "response", "split", "y", "pred")
  missing_cols <- setdiff(needed, names(pred))
  if (length(missing_cols) > 0L) {
    stop("summarise_uncertainty(): missing columns: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  if (!"sd_f" %in% names(pred)) {
    pred[c("sd_f", "sd_ppd", "lower", "upper")] <- NA_real_
  }
  keys <- unique(pred[c("method", "response", "split")])
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    d <- pred[pred$method == keys$method[i] &
                pred$response == keys$response[i] &
                pred$split == keys$split[i], ]
    z <- (d$y - d$pred) / d$sd_ppd
    data.frame(
      keys[i, , drop = FALSE],
      n = nrow(d),
      rmse = rmse(d$y, d$pred),
      bias = mean(d$pred - d$y),
      coverage = mean(d$lower <= d$y & d$y <= d$upper),
      width = mean(d$upper - d$lower),
      sd_f = mean(d$sd_f),
      sd_ppd = mean(d$sd_ppd),
      z_mean = mean(z),
      z_sd = stats::sd(z),
      z_out = mean(abs(z) > 1.96),
      row.names = NULL
    )
  })
  do.call(rbind, rows)
}

#' Rank correlation between uncertainty and error across splits
#'
#' Spearman correlation of the mean posterior SD with the RMSE, per method
#' and response. A positive value means more uncertainty where errors are
#' larger.
#'
#' @param s Output of [summarise_uncertainty()].
#' @param sd_col `"sd_ppd"` (predictive SD, reported) or `"sd_f"` (SD of f).
#' @return One row per method and response: `sd` (the column used), number
#'   of splits `n`, Spearman `rho` and its p-value `p`.
#' @export
uncertainty_error_correlation <- function(s, sd_col = "sd_ppd") {
  r <- spearman_with_rmse(s, sd_col)
  r$sd <- sd_col
  r[c("method", "response", "sd", "n", "rho", "p")]
}

#' Rank correlation between coverage and error across splits
#'
#' Spearman correlation of the interval coverage with the RMSE, per method
#' and response. A negative value means lower coverage where errors are
#' larger.
#'
#' @param s Output of [summarise_uncertainty()].
#' @return One row per method and response: number of splits `n`,
#'   Spearman `rho` and its p-value `p`.
#' @export
coverage_error_correlation <- function(s) {
  spearman_with_rmse(s, "coverage")
}

#' Spearman correlation of RMSE with one column, per method and response
#' @noRd
spearman_with_rmse <- function(s, col) {
  s <- s[!is.na(s[[col]]), ]
  keys <- unique(s[c("method", "response")])
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    d <- s[s$method == keys$method[i] & s$response == keys$response[i], ]
    ct <- suppressWarnings(
      stats::cor.test(d[[col]], d$rmse,
                method = "spearman", exact = FALSE) # ties: asymptotic p-value
    )
    data.frame(keys[i, , drop = FALSE], n = nrow(d),
               rho = unname(ct$estimate), p = ct$p.value, row.names = NULL)
  })
  do.call(rbind, rows)
}
