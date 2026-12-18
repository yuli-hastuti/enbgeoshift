make_tab <- function(mse_row1, mse_row2) {
  data.frame(grid_id  = rep(1:2, each = 4),
             eta      = rep(c(0.1, 0.3), each = 4),
             fold     = rep(c("1", "1", "2", "2"), 2),
             response = rep(c("Y1", "Y2"), 4),
             mse      = c(mse_row1, mse_row2))
}

test_that("criterion is the mean RMSE (Section 2.4), not the mean MSE", {
  # setting 1: RMSE 1, 1, 5, 5 -> CV RMSE 3;   mean MSE 13
  # setting 2: RMSE 3.2 in every cell -> CV RMSE 3.2; mean MSE 10.24
  tab <- make_tab(c(1, 1, 25, 25), rep(3.2^2, 4))
  expect_equal(select_theta(tab)$eta, 0.1)
})

test_that("cv_score holds the CV RMSE of every setting", {
  tab <- make_tab(c(1, 1, 25, 25), rep(3.2^2, 4))
  s <- attr(select_theta(tab), "cv_score")
  expect_equal(s$cv_rmse, c(3, 3.2))
})

test_that("responses are averaged within a fold before folds are averaged", {
  # setting 1: fold 1 (1, 9) -> RMSE 1, 3 -> 2; fold 2 (16, 16) -> 4; score 3
  tab <- make_tab(c(1, 9, 16, 16), rep(3.5^2, 4))
  expect_equal(attr(select_theta(tab), "cv_score")$cv_rmse[1], 3)
})

test_that("a setting with NA, NaN or Inf is never chosen", {
  expect_equal(select_theta(make_tab(c(NA, 1, 1, 1), rep(4, 4)))$eta, 0.3)
  expect_equal(select_theta(make_tab(c(1, Inf, 1, 1), rep(4, 4)))$eta, 0.3)
  expect_equal(select_theta(make_tab(rep(4, 4), c(1, 1, NaN, 1)))$eta, 0.1)
})

test_that("all settings failed gives an error", {
  expect_error(select_theta(make_tab(rep(NA, 4), rep(NaN, 4))), "failed")
})

test_that("ties go to the first setting", {
  expect_equal(select_theta(make_tab(rep(4, 4), rep(4, 4)))$eta, 0.1)
})

test_that("missing columns give an error", {
  expect_error(select_theta(make_tab(rep(1, 4), rep(2, 4))[, -5]), "mse")
})

test_that("only grid columns are returned", {
  th <- select_theta(make_tab(rep(1, 4), rep(2, 4)))
  expect_equal(names(th), "eta")
  expect_equal(nrow(th), 1L)
})
