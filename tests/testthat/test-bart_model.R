bart_toy <- function() {
  d <- madeup_dataset()
  list(x = d$x, Y = d$y, folds = rep(1:5, 10))
}
bart_fixed_toy <- function() {
  list(ntree = 10, nskip = 20, ndpost = 50, nchain = 1, base = 0.95,
       power = 2, nthread = 1)
}
bart_params_toy <- function(k = 2) {
  c(list(k = k, sigdf = 3, sigquant = 0.9), bart_fixed_toy())
}

test_that("the grid crosses sigma prior pairs with k", {
  g <- grid_bart(sigdf = c(3, 10), sigquant = c(0.9, 0.75), k = c(1, 2))
  expect_equal(nrow(g), 4)
  expect_equal(g$sigquant[g$sigdf == 10], c(0.75, 0.75))
  expect_type(g$k, "double")
  expect_error(grid_bart(c(3, 10), 0.9, 2))
})

test_that("fit_bart stops when a setting is missing", {
  t <- bart_toy()
  expect_error(fit_bart(t$x, t$Y, bart_params_toy()[-1], seed = 1), "k")
})

test_that("the tuning table has one MSE per setting, fold and response", {
  t <- bart_toy()
  grid <- grid_bart(3, 0.9, c(1, 2))
  tab <- tune_bart(t$x, t$Y, t$folds, grid, bart_fixed_toy(), seed_cv = 7)
  expect_equal(nrow(tab), nrow(grid) * length(unique(t$folds)) * ncol(t$Y))
  expect_named(tab, c("grid_id", "k", "sigdf", "sigquant", "fold", "response",
                      "mse"))
  # fold 3, response Y2, setting 2 by hand
  te <- which(t$folds == 3)
  p <- c(as.list(grid[2, ]), bart_fixed_toy())
  fit <- dbarts::bart(t$x[-te, ], t$Y$Y2[-te], x.test = t$x[te, ],
                      ntree = 10L, nskip = 20L, ndpost = 50L, nchain = 1L,
                      nthread = 1L, k = 2, sigdf = 3, sigquant = 0.9,
                      base = 0.95, power = 2, seed = 7, verbose = FALSE)
  manual <- mean((t$Y$Y2[te] - fit$yhat.test.mean)^2)
  expect_equal(tab$mse[tab$grid_id == 2 & tab$fold == 3 & tab$response == "Y2"],
               manual)
})

test_that("a failing setting gives NA and a warning", {
  t    <- bart_toy()
  grid <- data.frame(k = c(2, -1), sigdf = 3, sigquant = 0.9)
  w    <- testthat::capture_warnings(
  tab  <- tune_bart(t$x, t$Y, t$folds, grid, bart_fixed_toy(), seed_cv = 7))
  expect_true(all(is.na(tab$mse[tab$grid_id == 2])))
  expect_true(all(is.finite(tab$mse[tab$grid_id == 1])))
  expect_match(w[1], "grid row 2")
})

test_that("the final fit equals a direct dbarts fit with the same seed", {
  t <- bart_toy()
  fit <- fit_bart(t$x, t$Y, bart_params_toy(), seed = 11)
  direct <- dbarts::bart(t$x, t$Y$Y2, ntree = 10L, nskip = 20L, ndpost = 50L,
                         nchain = 1L, nthread = 1L, k = 2, sigdf = 3,
                         sigquant = 0.9, base = 0.95, power = 2,
                         keeptrees = TRUE, seed = 11, verbose = FALSE)
  u <- predict_bart_uncertainty(fit, t$x[1:5, ], level = 0.9, seed = 3)
  expect_equal(u$pred_f[u$response == "Y2"],
               colMeans(stats::predict(direct, newdata = t$x[1:5, ],
                                       type = "ev")))
})

test_that("prediction matches columns by name and keeps one row", {
  t <- bart_toy()
  fit <- fit_bart(t$x, t$Y, bart_params_toy(), seed = 11)
  p <- predict_bart_uncertainty(fit, t$x[1, ], level = 0.9, seed = 3)
  expect_equal(nrow(p), 2)          # one row per response
  expect_equal(
    predict_bart_uncertainty(fit, t$x[1:3, c("b", "a")], 0.9, seed = 3),
    predict_bart_uncertainty(fit, t$x[1:3, ], 0.9, seed = 3))
  expect_error(
    predict_bart_uncertainty(fit, t$x[, "a", drop = FALSE], 0.9, seed = 3),
    "lacks")
})

test_that("uncertainty output is long, reproducible and wider than f", {
  t <- bart_toy()
  fit <- fit_bart(t$x, t$Y, bart_params_toy(), seed = 11)
  u <- predict_bart_uncertainty(fit, t$x[1:4, ], level = 0.9, seed = 3)
  expect_named(u, c("response", "pred", "pred_f", "sd_f", "sigma", "sd_ppd",
                    "lower", "upper"))
  expect_equal(u$response, rep(c("Y1", "Y2"), each = 4))
  expect_false(isTRUE(all.equal(u$pred, u$pred_f)))
  expect_true(all(u$lower < u$upper))
  expect_true(all(u$sd_ppd > u$sd_f))
  expect_identical(u, predict_bart_uncertainty(fit, t$x[1:4, ], 0.9, seed = 3))
})

test_that("sd_ppd^2 is close to sd_f^2 + sigma^2", {
  t <- bart_toy()
  p <- bart_params_toy()
  p$ndpost <- 2000
  fit <- fit_bart(t$x, t$Y, p, seed = 11)
  u <- predict_bart_uncertainty(fit, t$x[1:4, ], level = 0.9, seed = 3)
  expect_equal(u$sd_ppd^2, u$sd_f^2 + u$sigma^2, tolerance = 0.1)
})

test_that("format_bart_theta has no commas", {
  txt <- format_bart_theta(bart_params_toy())
  expect_false(grepl(",", txt))
  expect_match(txt, "k=2")
})
