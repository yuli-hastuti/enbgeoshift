ridge_toy <- function() {
  d <- madeup_dataset()
  list(x = d$x, Y = d$y, folds = rep(1:5, 10),
       lambda = lambda_grid(10, 1e-3, 20))
}

test_that("the penalty grid is decreasing with the given ends", {
  l <- lambda_grid(100, 1e-4, 5)
  expect_equal(range(l), c(1e-4, 100))
  expect_true(all(diff(l) < 0))
  expect_error(lambda_grid(1, 2, 5))
})

test_that("the tuning table has one MSE per penalty, fold and response", {
  t <- ridge_toy()
  tab <- tune_ridge(t$x, t$Y, t$folds, t$lambda)
  expect_equal(nrow(tab), 20 * 5 * 2)
  te <- which(t$folds == 2)
  fit <- glmnet::glmnet(as.matrix(t$x[-te, ]), t$Y$Y2[-te], alpha = 0,
                        lambda = t$lambda)
  p <- predict(fit, newx = as.matrix(t$x[te, ]), s = t$lambda[7])
  expect_equal(tab$mse[tab$grid_id == 7 & tab$fold == 2 & tab$response == "Y2"],
               mean((t$Y$Y2[te] - p)^2))
})

test_that("select_theta picks one penalty from the table", {
  t <- ridge_toy()
  theta <- select_theta(tune_ridge(t$x, t$Y, t$folds, t$lambda))
  expect_named(theta, "lambda")
  expect_true(theta$lambda %in% t$lambda)
})

test_that("prediction uses the chosen penalty and is a matrix", {
  t <- ridge_toy()
  fit <- fit_ridge(t$x, t$Y, t$lambda, t$lambda[5])
  direct <- glmnet::glmnet(as.matrix(t$x), t$Y$Y1, alpha = 0, lambda = t$lambda)
  expect_equal(predict_ridge(fit, t$x[1:4, ])[, "Y1"],
               as.numeric(predict(direct, newx = as.matrix(t$x[1:4, ]),
                                  s = t$lambda[5])))
  expect_equal(dim(predict_ridge(fit, t$x[1, ])), c(1, 2))
  expect_equal(predict_ridge(fit, t$x[1:3, c("b", "a")]),
               predict_ridge(fit, t$x[1:3, ]))
  expect_error(fit_ridge(t$x, t$Y, t$lambda, 0.5))
})
