test_that("predict_xgboost returns rows x responses", {
  d <- xgb_toy()
  fit <- fit_xgboost(d$x, d$Y, xgb_params_one(), seed = 4)
  p1 <- predict_xgboost(fit, d$x[1, , drop = FALSE])
  expect_equal(dim(p1), c(1, 2))
  expect_equal(colnames(p1), c("Y1", "Y2"))
  expect_equal(dim(predict_xgboost(fit, d$x[1:5, ])), c(5, 2))
})

test_that("fit_xgboost stops on incomplete or wrong input", {
  d <- xgb_toy()
  p <- xgb_params_one()
  p$nrounds <- NULL
  expect_error(fit_xgboost(d$x, d$Y, p, seed = 4), "nrounds")
  p <- xgb_params_one()
  p$eta <- NULL
  expect_error(fit_xgboost(d$x, d$Y, p, seed = 4), "eta")
  expect_error(fit_xgboost(d$x, d$Y$Y1, xgb_params_one(),
  seed = 4), "names")
})

test_that("tune_xgboost table has the right size and a correct fold MSE", {
  d <- xgb_toy()
  g <- grid_xgb(c(0.1, 0.3), 2, 1, 1, 1)
  tab <- tune_xgboost(d$x, d$Y, d$folds, g, nrounds = 20, seed_cv = 3)
  expect_equal(nrow(tab), nrow(g) * length(unique(d$folds)) * ncol(d$Y))
  expect_equal(sort(unique(tab$response)), c("Y1", "Y2"))
  k <- 1
  m <- xgboost::xgb.train(
    params = list(objective = "reg:squarederror", nthread = 1, seed = 3,
                  eta = 0.1, max_depth = 2, min_child_weight = 1,
                  subsample = 1, colsample_bytree = 1),
    data = xgboost::xgb.DMatrix(as.matrix(d$x[d$folds != k, ]),
                                label = d$Y$Y1[d$folds != k]),
    nrounds = 20, verbose = 0)
  p <- stats::predict(m, xgboost::xgb.DMatrix(as.matrix(d$x[d$folds == k, ])))
  manual <- mean((d$Y$Y1[d$folds == k] - p)^2)
  expect_equal(
    tab$mse[tab$grid_id == 1 & tab$response == "Y1" & tab$fold == 1],
    manual)
})

test_that("a failing grid row gets NA and a warning, other rows stay finite", {
  d <- xgb_toy()
  g <- grid_xgb(0.1, 2, 1, c(1, 2), 1)     # subsample 2 is invalid
  w <- testthat::capture_warnings(
    tab <- tune_xgboost(d$x, d$Y, d$folds, g, nrounds = 20, seed_cv = 3)
  )
  expect_true(length(w) >= 1L)
  expect_match(w[1], "grid row 2")
  expect_true(all(is.na(tab$mse[tab$grid_id == 2])))
  expect_true(all(is.finite(tab$mse[tab$grid_id == 1])))
})

test_that("fit_xgboost equals xgb.train with one seed for all responses", {
  d <- xgb_toy()
  fit <- fit_xgboost(d$x, d$Y, xgb_params_one(), seed = 4)
  direct <- xgboost::xgb.train(
    params = list(objective = "reg:squarederror", nthread = 1, seed = 4,
                  eta = 0.1, max_depth = 2, min_child_weight = 1,
                  subsample = 1, colsample_bytree = 1),
    data = xgboost::xgb.DMatrix(as.matrix(d$x), label = d$Y$Y2),
    nrounds = 20, verbose = 0)
  p_direct <- as.numeric(stats::predict(direct,
                                        xgboost::xgb.DMatrix(as.matrix(d$x))))
  expect_equal(predict_xgboost(fit, d$x)[, "Y2"], p_direct)
})

test_that("the seed controls subsampling", {
  d <- xgb_toy()
  p <- c(as.list(grid_xgb(0.1, 2, 1, 0.8, 0.8)[1, ]), nrounds = 20)
  p4a <- predict_xgboost(fit_xgboost(d$x, d$Y, p, seed = 4), d$x)
  p4b <- predict_xgboost(fit_xgboost(d$x, d$Y, p, seed = 4), d$x)
  p5  <- predict_xgboost(fit_xgboost(d$x, d$Y, p, seed = 5), d$x)
  expect_identical(p4a, p4b)
  expect_false(identical(p4a, p5))
})

test_that("predict_xgboost matches predictor columns by name", {
  d <- xgb_toy()
  fit <- fit_xgboost(d$x, d$Y, xgb_params_one(), seed = 4)
  expect_equal(predict_xgboost(fit, d$x[, c("b", "a")]),
               predict_xgboost(fit, d$x))
  expect_error(predict_xgboost(fit, d$x[, "a", drop = FALSE]), "lacks")
})

test_that("xgb_theta has no commas", {
  txt <- xgb_theta(xgb_params_one())
  expect_false(grepl(",", txt))
  expect_match(txt, "nrounds=20")
})
