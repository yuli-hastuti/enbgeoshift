#' Summarise results over splits
#'
#' @param res Results with columns `method`, `response` and the metrics.
#' @param metrics Names of the metric columns.
#' @return Mean and SD of every metric for each method and response.
#' @export
summarise_runs <- function(res, metrics = c("rmse", "mae", "r2")) {
  keys <- unique(res[c("method", "response")])
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    d <- res[res$method == keys$method[i] & res$response == keys$response[i], ]
    stats_i <- unlist(lapply(metrics, function(m) {
      stats::setNames(c(mean(d[[m]]), stats::sd(d[[m]])),
                      paste0(m, c("_mean", "_sd")))
    }))
    data.frame(keys[i, , drop = FALSE], n = nrow(d),
               t(stats_i), row.names = NULL)
  })
  do.call(rbind, rows)
}

#' Corrected resampled t-test of Nadeau and Bengio
#'
#' Paired test for the difference between two methods evaluated on the same
#' repeated training/test splits. The variance of the mean difference is
#' `(1/J + n_test/n_train) * var(d)` instead of `var(d)/J` (Nadeau and Bengio,
#' 2003), because the training sets of different splits overlap.
#'
#' @param a,b Numeric vectors of a metric for two methods, paired by split.
#' @param n_train,n_test Sizes of the training and test sets of one split.
#' @return A named numeric vector: `mean_diff` (mean of `a - b`), `t`, `df`
#'   and the two-sided `p` value.
#' @references Nadeau, C. and Bengio, Y. (2003). Inference for the
#'   generalization error. *Machine Learning*, 52, 239-281.
#' @export
corrected_resampled_ttest <- function(a, b, n_train, n_test) {
  stopifnot(length(a) == length(b), length(a) >= 2, n_train > 0, n_test >= 0)
  d <- a - b
  J <- length(d)
  se <- sqrt((1 / J + n_test / n_train) * stats::var(d))
  t <- mean(d) / se
  c(mean_diff = mean(d), t = t, df = J - 1,
    p = 2 * stats::pt(-abs(t), df = J - 1))
}

#' Compare a reference method with every other method
#'
#' Pairs the reference with each other method by `split` and tests the
#' difference for every metric and response. `improvement` is positive when
#' the reference is better (other minus reference for error metrics,
#' reference minus other for R2). The Nadeau-Bengio test uses the means of
#' `n_train` and `n_test`.
#'
#' @param res Results with columns `method`, `response`, `split`, `n_train`,
#'   `n_test` and the metrics, e.g. from [read_results()].
#' @param reference Name of the reference method, e.g. `"bart"`.
#' @param metrics Names of the metric columns.
#' @param lower_is_better Named logical: `TRUE` where smaller is better.
#' @param test `"nadeau_bengio"` or `"wilcoxon"` (paired signed-rank test).
#' @param adjust Method passed to [stats::p.adjust()].
#' @param family p-values adjusted together: per compared method
#'   (`"method"`), per response and metric (`"response"`) or `"all"`.
#' @return A data frame with one row per compared method, response and
#'   metric: `improvement`, `p` and `p_adj`.
#' @export

compare_methods <- function(res, reference, metrics = c("rmse", "mae", "r2"),
                            lower_is_better = c(rmse = TRUE, mae = TRUE,
                                                r2 = FALSE),
                            test = c("nadeau_bengio", "wilcoxon"),
                            adjust = "holm",
                            family = c("method", "response", "all")) {
  test <- match.arg(test)
  family <- match.arg(family)
  stopifnot(all(metrics %in% names(lower_is_better)))
  others <- setdiff(unique(res$method), reference)
  rows <- list()
  for (m in others) {
    for (j in unique(res$response)) {
      a <- res[res$method == reference & res$response == j, ]
      a <- a[order(a$split), ]
      b <- res[res$method == m & res$response == j, ]
      b <- b[order(b$split), ]
      if (!identical(a$split, b$split)) {
        stop("Results of ", m, " are not paired with ",
             reference, call. = FALSE)
      }
      for (k in metrics) {
        # ordered so that a positive difference always favours the reference
        if (lower_is_better[[k]]) {
          first <- b[[k]]
          second <- a[[k]]
        } else {
          first <- a[[k]]
          second <- b[[k]]
        }
        if (test == "nadeau_bengio") {
          p <- corrected_resampled_ttest(first, second,
                                         n_train = mean(a$n_train),
                                         n_test = mean(a$n_test))[["p"]]
        } else {
          p <- stats::wilcox.test(first, second, paired = TRUE)$p.value
        }
        rows[[length(rows) + 1]] <- data.frame(
          reference = reference, method = m, response = j, metric = k,
          improvement = mean(first - second), p = p
        )
      }
    }
  }
  out <- do.call(rbind, rows)
  group <- switch(family,
                  method = out$method,
                  response = paste(out$response, out$metric),
                  all = rep("all", nrow(out)))
  out$p_adj <- stats::ave(out$p, group,
                          FUN = function(p) stats::p.adjust(p, adjust))
  out
}

#' Read the per-split results of several methods
#'
#' Reads every `<method>_all_results.csv` in `dir`.
#'
#' @param dir Folder of one design, e.g. `"results/0.3.0/80_20_split"`.
#' @param n_train,n_test Set sizes, used when the files have no such columns.
#' @return One row per method, split and response, with `method`, `split`,
#'   `response`, `n_train`, `n_test`, `rmse`, `mae` and `r2`, as needed by
#'   [compare_methods()].
#' @export

read_results <- function(dir, n_train = NULL, n_test = NULL) {
  files <- list.files(dir, pattern = "_all_results\\.csv$", full.names = TRUE)
  if (length(files) == 0L) stop("No *_all_results.csv in ", dir, call. = FALSE)
  out <- lapply(files, function(f) {
    w <- utils::read.csv(f)
    if (is.null(w$n_train)) {
      if (is.null(n_train) || is.null(n_test)) {
        stop(basename(f), " has no n_train/n_test: give them as arguments.",
             call. = FALSE)
      }
      w$n_train <- n_train
      w$n_test <- n_test
    }
    resp <- unique(sub("^rmse_", "", grep("^rmse_", names(w), value = TRUE)))
    do.call(rbind, lapply(resp, function(j) data.frame(
      method = sub("_all_results\\.csv$", "", basename(f)), split = w$iter,
      response = toupper(j), n_train = w$n_train, n_test = w$n_test,
      rmse = w[[paste0("rmse_", j)]], mae = w[[paste0("mae_", j)]],
      r2 = w[[paste0("r2_", j)]])))
  })
  do.call(rbind, out)
}
