test_that("the corrected test matches the formula by hand", {
  a <- c(1.0, 1.2, 0.9, 1.1, 1.3)
  b <- c(1.1, 1.1, 1.0, 1.3, 1.2)
  d <- a - b
  t_hand <- mean(d) / sqrt((1 / 5 + 154 / 614) * var(d))
  r <- corrected_resampled_ttest(a, b, n_train = 614, n_test = 154)
  expect_equal(r[["t"]], t_hand)
  expect_equal(r[["p"]], 2 * pt(-abs(t_hand), df = 4))
})

test_that("n_test = 0 gives the ordinary paired t-test", {
  a <- c(1.0, 1.2, 0.9, 1.1, 1.3)
  b <- c(1.1, 1.1, 1.0, 1.3, 1.2)
  r <- corrected_resampled_ttest(a, b, n_train = 614, n_test = 0)
  expect_equal(r[["p"]], t.test(a, b, paired = TRUE)$p.value)
})

test_that("the correction makes the p-value larger", {
  withr::with_seed(1, d <- rnorm(100, 0.02, 0.03))
  r_naive <- corrected_resampled_ttest(1 + d, rep(1, 100), 614, 0)
  r_nb <- corrected_resampled_ttest(1 + d, rep(1, 100), 614, 154)
  expect_gt(r_nb[["p"]], r_naive[["p"]])
})

madeup_results <- function() {
  withr::with_seed(2, {
    res <- expand.grid(split = 1:20, response = c("Y1", "Y2"),
                       method = c("bart", "rf", "ols"),
                       stringsAsFactors = FALSE)
    res$n_train <- 614
    res$n_test <- 154
    worse <- (res$method == "ols") * 0.5
    res$rmse <- 1 + worse + rnorm(nrow(res), sd = 0.05)
    res$r2 <- 0.9 - worse / 5 + rnorm(nrow(res), sd = 0.01)
  })
  res
}

test_that("summarise_runs gives the mean and SD per method and response", {
  res <- madeup_results()
  s <- summarise_runs(res, metrics = "rmse")
  expect_equal(nrow(s), 3 * 2)
  r <- res$rmse[res$method == "rf" & res$response == "Y2"]
  expect_equal(s$rmse_mean[s$method == "rf" & s$response == "Y2"], mean(r))
  expect_equal(s$rmse_sd[s$method == "rf" & s$response == "Y2"], sd(r))
})

test_that("positive improvement favours the reference for every metric", {
  res <- madeup_results()
  out <- compare_methods(res, "bart", metrics = c("rmse", "r2"))
  expect_equal(nrow(out), 2 * 2 * 2)
  ols <- out[out$method == "ols", ]
  expect_true(all(ols$improvement > 0))
  a <- res$rmse[res$method == "bart" & res$response == "Y1"]
  b <- res$rmse[res$method == "ols" & res$response == "Y1"]
  expect_equal(ols$improvement[ols$response == "Y1" & ols$metric == "rmse"],
               mean(b - a))
})

test_that("set sizes come from the results", {
  res <- madeup_results()
  out <- compare_methods(res, "bart", metrics = "rmse")
  a <- res$rmse[res$method == "bart" & res$response == "Y1"]
  b <- res$rmse[res$method == "rf" & res$response == "Y1"]
  expect_equal(out$p[out$response == "Y1" & out$method == "rf"],
               corrected_resampled_ttest(b, a, 614, 154)[["p"]])
})

test_that("Holm families: per compared method (default), per response, all", {
  res <- madeup_results()
  m <- c("rmse", "r2")
  by_method <- compare_methods(res, "bart", metrics = m)
  rf <- by_method[by_method$method == "rf", ]
  expect_equal(rf$p_adj, p.adjust(rf$p, "holm"))  # 2 metrics x 2 responses
  by_resp <- compare_methods(res, "bart", metrics = m, family = "response")
  y1 <- by_resp[by_resp$response == "Y1" & by_resp$metric == "rmse", ]
  expect_equal(y1$p_adj, p.adjust(y1$p, "holm"))  # 2 compared methods
  all <- compare_methods(res, "bart", metrics = m, family = "all")
  expect_equal(all$p_adj, p.adjust(all$p, "holm"))
})

test_that("unpaired results give an error", {
  res <- madeup_results()
  res <- res[!(res$method == "rf" & res$split == 3), ]
  expect_error(compare_methods(res, "bart", metrics = "rmse"), "paired")
})

test_that("the Wilcoxon option uses the paired signed-rank test", {
  res <- madeup_results()
  out <- compare_methods(res, "bart", metrics = "rmse", test = "wilcoxon")
  a <- res$rmse[res$method == "bart" & res$response == "Y1"]
  b <- res$rmse[res$method == "rf" & res$response == "Y1"]
  expect_equal(out$p[out$response == "Y1" & out$method == "rf"],
               wilcox.test(b, a, paired = TRUE)$p.value)
})

test_that("read_results turns all_results files into long rows", {
  dir <- withr::local_tempdir()
  w <- data.frame(iter = 1:3, rmse_y1 = 1:3, mae_y1 = 4:6, r2_y1 = 0.9,
                  rmse_y2 = 7:9, mae_y2 = 1, r2_y2 = 0.8,
                  time = 1, tuned = "a=1")
  utils::write.csv(w, file.path(dir, "bart_all_results.csv"), row.names = FALSE)
  expect_error(read_results(dir), "n_train")
  r <- read_results(dir, n_train = 614, n_test = 154)
  expect_equal(nrow(r), 3 * 2)
  expect_equal(r$rmse[r$response == "Y2"], 7:9)
  expect_equal(unique(r$method), "bart")
  w$n_train <- 704
  w$n_test <- 64
  utils::write.csv(w, file.path(dir, "bart_all_results.csv"), row.names = FALSE)
  expect_equal(unique(read_results(dir)$n_test), 64)
})
