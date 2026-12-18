test_that("perfect predictions give zero error and R2 of one", {
  y <- c(3, 5, 8)
  expect_equal(sse(y, y), 0)
  expect_equal(rmse(y, y), 0)
  expect_equal(mae(y, y), 0)
  expect_equal(r2(y, y), 1)
})

test_that("metrics match hand calculations", {
  y <- c(1, 2, 3)
  yhat <- c(1, 2, 4)
  expect_equal(sse(y, yhat), 1)
  expect_equal(rmse(y, yhat), sqrt(1 / 3))
  expect_equal(mae(y, yhat), 1 / 3)
  expect_equal(r2(y, yhat), 0.5)
})

test_that("RMSE and MAE differ when one error is large", {
  y <- c(0, 0)
  yhat <- c(0, 2)
  expect_equal(sse(y, yhat), 4)
  expect_equal(rmse(y, yhat), sqrt(2))
  expect_equal(mae(y, yhat), 1)
})

test_that("predicting the mean gives R2 of zero", {
  y <- c(1, 2, 3)
  expect_equal(r2(y, rep(mean(y), 3)), 0)
})

test_that("vectors of different length give an error", {
  expect_error(sse(1:3, 1:2), "length")
  expect_error(rmse(1:3, 1:2), "length")
  expect_error(mae(1:3, 1:2), "length")
  expect_error(r2(1:3, 1:2), "length")
})

test_that("metrics stop on NA or empty input", {
  expect_error(rmse(c(1, NA), c(1, 2)))
  expect_error(mae(c(1, 2), c(NA, 2)))
  expect_error(sse(numeric(0), numeric(0)))
})

test_that("r2 is NA when all observed values are equal", {
  expect_true(is.na(r2(c(2, 2, 2), c(1, 2, 3))))
})
