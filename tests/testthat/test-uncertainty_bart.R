test_that("summarise_uncertainty gives the per-split summaries", {
  pred <- data.frame(method = "bart", response = "Y1", split = 1,
                     y = c(1, 2, 3, 10), pred = c(1, 3, 3, 6),
                     sd_f = 0.5, sd_ppd = c(1, 1, 2, 1),
                     lower = c(0, 2.5, 1, 5), upper = c(2, 3.5, 5, 7))
  s <- summarise_uncertainty(pred)
  expect_equal(s$bias, mean(c(0, 1, 0, -4)))
  expect_equal(s$coverage, 0.5)
  expect_equal(s$width, mean(c(2, 1, 4, 2)))
  expect_equal(s$sd_ppd, 1.25)
  expect_equal(s$z_mean, mean(c(0, -1, 0, 4)))
  expect_equal(s$z_sd, stats::sd(c(0, -1, 0, 4)))
  expect_equal(s$z_out, 0.25)
})

test_that("methods without uncertainty get NA in the uncertainty columns", {
  pred <- data.frame(method = "ols", response = "Y1", split = 1,
                     y = c(1, 2), pred = c(1.5, 2))
  s <- summarise_uncertainty(pred)
  expect_equal(s$bias, 0.25)
  expect_true(all(is.na(s[c("coverage", "width", "sd_ppd", "z_mean", "z_sd",
                            "z_out")])))
})

test_that("summarise_uncertainty stops when a column is missing", {
  pred <- data.frame(method = "bart", response = "Y1", split = 1,
                     y = 1:3, pred = 1:3)
  expect_error(summarise_uncertainty(pred[, -1]), "method")
})

sd_toy <- function() {
  data.frame(method = "bart", response = "Y1", split = 1:5,
             rmse = 1:5, sd_ppd = c(2, 1, 4, 3, 5), sd_f = 5:1)
}

test_that("uncertainty_error_correlation uses sd_ppd by default", {
  s <- sd_toy()
  r <- uncertainty_error_correlation(s)
  expect_equal(r$sd, "sd_ppd")
  expect_equal(r$rho, stats::cor(s$sd_ppd, s$rmse, method = "spearman"))
  expect_named(r, c("method", "response", "sd", "n", "rho", "p"))
})

test_that("uncertainty_error_correlation can use sd_f", {
  s <- sd_toy()
  r <- uncertainty_error_correlation(s, sd_col = "sd_f")
  expect_equal(r$sd, "sd_f")
  expect_equal(r$rho, stats::cor(s$sd_f, s$rmse, method = "spearman"))
})

test_that("coverage_error_correlation skips methods without coverage", {
  s <- data.frame(method = rep(c("bart", "ols"), each = 5), response = "Y1",
                  split = rep(1:5, 2), rmse = rep(1:5, 2),
                  coverage = c(1, 0.8, 0.9, 0.2, 0, rep(NA, 5)))
  r <- coverage_error_correlation(s)
  expect_equal(r$method, "bart")
  expect_equal(r$rho, stats::cor(s$rmse[1:5], s$coverage[1:5],
                                 method = "spearman"))
})
