test_that("coefficients equal separate lm fits", {
  d <- madeup_dataset()
  fit <- fit_ols(d$x, d$y)
  one <- stats::lm(Y2 ~ ., data = data.frame(Y2 = d$y$Y2, d$x))
  expect_equal(unname(fit$coefficients[, "Y2"]), unname(stats::coef(one)))
})

test_that("prediction is a matrix, also for one row", {
  d <- madeup_dataset()
  fit <- fit_ols(d$x, d$y)
  p <- predict_ols(fit, d$x[1, ])
  expect_equal(dim(p), c(1, 2))
  expect_equal(colnames(p), c("Y1", "Y2"))
  expect_equal(predict_ols(fit, d$x[1:3, c("b", "a")]),
               predict_ols(fit, d$x[1:3, ]))
})

test_that("Y without names gives an error", {
  d <- madeup_dataset()
  expect_error(fit_ols(d$x, unname(as.matrix(d$y))), "names")
})

test_that("ols runs through evaluate_splits", {
  d <- madeup_dataset()
  m <- evaluate_splits(d$x, d$y, list(1:40), fit_ols, predict_ols)
  one <- stats::lm(Y1 ~ ., data = data.frame(Y1 = d$y$Y1, d$x)[1:40, ])
  p <- stats::predict(one, newdata = d$x[41:50, ])
  expect_equal(m$rmse[m$response == "Y1"], rmse(d$y$Y1[41:50], p))
})
