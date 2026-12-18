ranger_toy <- function() {
  d <- madeup_dataset()
  list(x = d$x, Y = d$y, folds = rep(1:5, 10))
}
rf_fixed_toy <- function() {
  list(num.trees = 30, splitrule = "variance", oob.error = FALSE,
       num.threads = 1)
}

test_that("grids have ranger names and integer values", {
  g <- grid_rf(mtry = c(1, 2), node_size_min = c(1, 5))
  expect_named(g, c("mtry", "min.node.size"))
  expect_equal(nrow(g), 4)
  e <- grid_et(mtry = 2, node_size_min = c(1, 5), num_random_splits = c(1, 5))
  expect_named(e, c("mtry", "min.node.size", "num.random.splits"))
  expect_type(e$num.random.splits, "integer")
})

test_that("the tuning table has one MSE per setting, fold and response", {
  t <- ranger_toy()
  grid <- grid_rf(c(1, 2), 5)
  tab <- tune_ranger(t$x, t$Y, t$folds, grid, rf_fixed_toy(), seed_cv = 7)
  expect_equal(nrow(tab), 2 * 5 * 2)
  te <- which(t$folds == 4)
  fit <- ranger::ranger(x = t$x[-te, ], y = t$Y$Y1[-te], seed = 7,
                        mtry = 2L, min.node.size = 5L, num.trees = 30,
                        splitrule = "variance", oob.error = FALSE,
                        num.threads = 1)
  manual <- mean((t$Y$Y1[te] - predict(fit, data = t$x[te, ])$predictions)^2)
  expect_equal(tab$mse[tab$grid_id == 2 & tab$fold == 4 & tab$response == "Y1"],
               manual)
})

test_that("a failing setting gives NA and a warning", {
  t <- ranger_toy()
  grid <- data.frame(mtry = c(1L, 10L), min.node.size = 5L)
  w <- testthat::capture_warnings(utils::capture.output(
    tab <- tune_ranger(t$x, t$Y, t$folds, grid, rf_fixed_toy(),
                       seed_cv = 7),
    type = "message"))
  expect_true(all(is.na(tab$mse[tab$grid_id == 2])))
  expect_true(all(is.finite(tab$mse[tab$grid_id == 1])))
  expect_match(w[1], "grid row 2")
})

test_that("the final fit equals a direct ranger fit with the same seed", {
  t <- ranger_toy()
  params <- c(list(mtry = 1L, min.node.size = 5L), rf_fixed_toy())
  fit <- fit_ranger(t$x, t$Y, params, seed = 11)
  direct <- ranger::ranger(x = t$x, y = t$Y$Y2, seed = 11, mtry = 1L,
                           min.node.size = 5L, num.trees = 30,
                           splitrule = "variance", oob.error = FALSE,
                           num.threads = 1)
  expect_equal(predict_ranger(fit, t$x[1:5, ])[, "Y2"],
               predict(direct, data = t$x[1:5, ])$predictions)
})

test_that("prediction is a matrix, also for one row", {
  t <- ranger_toy()
  params <- c(list(mtry = 1L, min.node.size = 5L), rf_fixed_toy())
  fit <- fit_ranger(t$x, t$Y, params, seed = 11)
  p <- predict_ranger(fit, t$x[1, ])
  expect_equal(dim(p), c(1, 2))
  expect_equal(colnames(p), c("Y1", "Y2"))
  expect_equal(predict_ranger(fit, t$x[1:3, c("b", "a")]),
               predict_ranger(fit, t$x[1:3, ]))
})

test_that("format_ranger_theta has no commas", {
  txt <- format_ranger_theta(c(list(mtry = 2L, min.node.size = 1L,
                                    num.random.splits = 5L), rf_fixed_toy()))
  expect_false(grepl(",", txt))
  expect_match(txt, "num.random.splits=5")
})
