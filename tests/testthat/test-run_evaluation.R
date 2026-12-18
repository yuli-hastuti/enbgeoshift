# Stand-in method: predicts the training mean, so results are easy to check
fake_mean <- function(tuned = FALSE) {
  fit <- function(x, y, folds = NULL) {
    cv <- if (is.null(folds)) NULL else
      data.frame(grid_id = 1, fold = sort(unique(folds)), response = "Y1",
                 mse = 1)
    list(means = colMeans(y), tuned = "k=1", cv = cv)
  }
  predict <- function(fit, new_x) {
    matrix(rep(fit$means, each = nrow(new_x)), nrow = nrow(new_x),
           dimnames = list(NULL, names(fit$means)))
  }
  list(fit = fit, predict = predict, tuned = tuned)
}
fake_registry <- function() list(plain = fake_mean(), tuned = fake_mean(TRUE))
two_splits <- function() list(1:40, 11:50)
two_folds <- function() list(rep(1:5, 8), rep(1:4, 10))

test_that("the registry holds the six methods of the protocol", {
  reg <- method_registry(madeup_config())
  expect_setequal(names(reg), c("ols", "ridge", "rf", "et", "xgboost", "bart"))
  expect_true(reg$xgboost$tuned)
  expect_false(reg$ols$tuned)
})

test_that("unknown methods give an error", {
  d <- madeup_dataset()
  expect_error(run_methods(d$x, d$y, fake_registry(), "lasso", two_splits(),
                           two_folds(), FALSE), "Unknown methods: lasso")
})

test_that("run_methods adds the method and keeps the CV tables", {
  d <- madeup_dataset()
  res <- run_methods(d$x, d$y, fake_registry(), c("plain", "tuned"),
                     two_splits(), two_folds(), keep_predictions = TRUE)
  expect_equal(nrow(res$metrics), 2 * 2 * 2)
  expect_equal(unique(res$metrics$method), c("plain", "tuned"))
  expect_equal(nrow(res$predictions), 2 * 2 * 2 * 10)
  expect_equal(unique(res$cv$method), "tuned")
  expect_equal(nrow(res$cv[res$cv$split == 2, ]), 4)
})

test_that("without tuned methods the CV table is NULL", {
  d <- madeup_dataset()
  res <- run_methods(d$x, d$y, fake_registry(), "plain", two_splits(),
                     two_folds(), keep_predictions = TRUE)
  expect_null(res$cv)
})

test_that("write_evaluation writes one row per split and reads back", {
  d <- madeup_dataset()
  res <- run_methods(d$x, d$y, fake_registry(), "tuned", two_splits(),
                     two_folds(), keep_predictions = TRUE)
  dir <- withr::local_tempdir()
  paths <- write_evaluation(res, dir, "tuned", geometry = TRUE)
  expect_equal(basename(paths), c("tuned_all_results.csv",
                                  "tuned_predictions.csv", "tuned_cv_mse.csv"))
  w <- utils::read.csv(paths[["all_results"]])
  expect_equal(names(w), c("iter", "held_out_geometry", "rmse_y1", "mae_y1",
                           "r2_y1", "rmse_y2", "mae_y2", "r2_y2", "n_train",
                           "n_test", "time", "tuned"))
  expect_equal(nrow(w), 2)
  expect_equal(w$rmse_y2[2],
               res$metrics$rmse[res$metrics$split == 2 &
                                  res$metrics$response == "Y2"])
})

test_that("write_evaluation refuses results of several methods", {
  d <- madeup_dataset()
  res <- run_methods(d$x, d$y, fake_registry(), c("plain", "tuned"),
                     two_splits(), two_folds(), keep_predictions = TRUE)
  expect_error(write_evaluation(res, withr::local_tempdir(), "x"),
               "one method")
})

test_that("the xgboost entry tunes, refits and predicts", {
  d <- madeup_dataset()
  cfg <- madeup_config()
  reg <- method_registry(cfg)
  folds <- rep(1:5, 10)
  fit <- reg$xgboost$fit(d$x, d$y, folds, split = 1)
  n_settings <- length(cfg$xgboost$eta) * length(cfg$xgboost$min_child_weight)
  expect_equal(nrow(fit$cv), n_settings * ncol(d$y) * 5)
  expect_match(fit$tuned, "nrounds=20")
  expect_false(grepl(",", fit$tuned))
  pred <- reg$xgboost$predict(fit, d$x[1:3, ])
  expect_equal(dim(pred), c(3, 2))
  expect_equal(colnames(pred), c("Y1", "Y2"))
})

test_that("xgboost seeds follow the split number", {
  d <- madeup_dataset()
  reg <- method_registry(madeup_config())
  folds <- rep(1:5, 10)
  p <- function(split) {
    reg$xgboost$predict(reg$xgboost$fit(d$x, d$y, folds, split), d$x)
  }
  p1 <- p(1)
  expect_identical(p1, p(1))
  expect_false(isTRUE(all.equal(p1, p(2))))
})

test_that("xgboost runs through evaluate_splits with folds and split", {
  d <- madeup_dataset()
  cfg <- madeup_config()
  res <- run_methods(d$x, d$y, method_registry(cfg), "xgboost",
                     two_splits(), two_folds(), keep_predictions = TRUE)
  expect_equal(nrow(res$metrics), 2 * 2)
  expect_true(all(is.finite(res$metrics$rmse)))
  expect_equal(sort(unique(res$cv$split)), c(1, 2))
  n_settings <- length(cfg$xgboost$eta) * length(cfg$xgboost$min_child_weight)
  n_folds_2 <- length(unique(two_folds()[[2]]))
  expect_equal(nrow(res$cv[res$cv$split == 2, ]),
               n_settings * ncol(d$y) * n_folds_2)
})

test_that("bart: tuning, refit and intervals; seeds follow the split", {
  d <- madeup_dataset()
  cfg <- madeup_config()
  reg <- method_registry(cfg)
  folds <- rep(1:5, 10)
  fit <- reg$bart$fit(d$x, d$y, folds, split = 1)
  expect_equal(nrow(fit$cv), length(cfg$bart$k) * ncol(d$y) * 5)
  expect_false(grepl(",", fit$tuned))
  u <- reg$bart$predict(fit, d$x[1:3, ], split = 1)
  expect_equal(nrow(u), 3 * 2)
  expect_true(all(c("lower", "upper", "sd_ppd") %in% names(u)))
  expect_identical(u, reg$bart$predict(reg$bart$fit(d$x, d$y, folds, 1),
                                       d$x[1:3, ], split = 1))
  fit2 <- reg$bart$fit(d$x, d$y, folds, 2)
  u2 <- reg$bart$predict(fit2, d$x[1:3, ], split = 2)
  expect_false(isTRUE(all.equal(u$pred, u2$pred)))
})

test_that("bart runs through evaluate_splits and keeps the interval columns", {
  d <- madeup_dataset()
  res <- run_methods(d$x, d$y, method_registry(madeup_config()), "bart",
                     two_splits(), two_folds(), keep_predictions = TRUE)
  expect_equal(nrow(res$metrics), 2 * 2)
  expect_equal(nrow(res$predictions), 2 * 2 * 10)
  expect_true(all(c("lower", "upper", "sd_f", "sd_ppd") %in%
                    names(res$predictions)))
})

test_that("rf and et run through evaluate_splits; seeds follow the split", {
  d <- madeup_dataset()
  cfg <- madeup_config()
  reg <- method_registry(cfg)
  res <- run_methods(d$x, d$y, reg, c("rf", "et"), two_splits(), two_folds(),
                     keep_predictions = TRUE)
  expect_equal(nrow(res$metrics), 2 * 2 * 2)
  expect_true(all(is.finite(res$metrics$rmse)))
  n_et <- length(cfg$et$mtry) * length(cfg$et$node_size_min) *
    length(cfg$et$num_random_splits)
  n_folds_2 <- length(unique(two_folds()[[2]]))
  expect_equal(nrow(res$cv[res$cv$method == "et" & res$cv$split == 2, ]),
               n_et * ncol(d$y) * n_folds_2)
  folds <- rep(1:5, 10)
  p <- function(split) reg$rf$predict(reg$rf$fit(d$x, d$y, folds, split), d$x)
  p1 <- p(1)
  expect_identical(p1, p(1))
  expect_false(isTRUE(all.equal(p1, p(2))))
  expect_match(reg$et$fit(d$x, d$y, folds, 1)$tuned, "splitrule=extratrees")
})

test_that("a missing number of trees stops the run", {
  cfg <- madeup_config()
  cfg$rf$num_trees <- NULL
  d <- madeup_dataset()
  reg <- method_registry(cfg)
  expect_error(reg$rf$fit(d$x, d$y, rep(1:5, 10), 1), "rf\\$num_trees")
})

test_that("a missing BART setting stops the run", {
  cfg <- madeup_config()
  cfg$bart$nskip <- NULL
  d <- madeup_dataset()
  reg <- method_registry(cfg)
  expect_error(reg$bart$fit(d$x, d$y, rep(1:5, 10), 1),
               "bart\\$nskip")
})

test_that("ols and ridge run through evaluate_splits", {
  d <- madeup_dataset()
  cfg <- madeup_config()
  res <- run_methods(d$x, d$y, method_registry(cfg), c("ols", "ridge"),
                     two_splits(), two_folds(), keep_predictions = TRUE)
  expect_equal(nrow(res$metrics), 2 * 2 * 2)
  expect_true(all(is.finite(res$metrics$rmse)))
  n_folds_2 <- length(unique(two_folds()[[2]]))
  expect_equal(nrow(res$cv[res$cv$method == "ridge" & res$cv$split == 2, ]),
               cfg$ridge$number_of_lambda * ncol(d$y) * n_folds_2)
  expect_match(res$metrics$tuned[res$metrics$method == "ridge"][1], "lambda=")
})
