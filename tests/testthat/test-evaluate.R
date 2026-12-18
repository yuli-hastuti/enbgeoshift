# a method that predicts the training mean of each response
mean_fit <- function(x, Y, folds = NULL) {
  cv <- if (is.null(folds)) NULL else
    data.frame(grid_id = 1, fold = sort(unique(folds)),
               response = "Y1", mse = 1)
  list(means = colMeans(Y), tuned = "k=1", cv = cv,
       n_folds = length(folds))
}
mean_predict <- function(fit, new_x) {
  matrix(rep(fit$means, each = nrow(new_x)), nrow = nrow(new_x),
         dimnames = list(NULL, names(fit$means)))
}
two_splits <- function() list(1:40, 11:50)

test_that("one row per split and response, with correct RMSE", {
  d <- madeup_dataset()
  m <- evaluate_splits(d$x, d$y, two_splits(), mean_fit, mean_predict)
  expect_equal(nrow(m), 2 * 2)
  expect_equal(m$response, c("Y1", "Y2", "Y1", "Y2"))
  test1 <- 41:50
  expect_equal(m$rmse[1], rmse(d$y$Y1[test1], rep(mean(d$y$Y1[1:40]), 10)))
  expect_equal(m$tuned, rep("k=1", 4))
})

test_that("the method is fitted once per split for all responses", {
  d <- madeup_dataset()
  calls <- 0
  counting_fit <- function(x, Y) {
    calls <<- calls + 1
    expect_equal(ncol(Y), 2)
    mean_fit(x, Y)
  }
  evaluate_splits(d$x, d$y, two_splits(), counting_fit, mean_predict)
  expect_equal(calls, 2)
})

test_that("inner folds of split r reach fit_model", {
  d <- madeup_dataset()
  f <- list(rep(1:5, 8), rep(1:4, 10))
  res <- evaluate_splits(d$x, d$y, two_splits(), mean_fit, mean_predict,
                         folds = f, keep_predictions = TRUE)
  expect_equal(sort(unique(res$cv$split)), c(1, 2))
  expect_equal(nrow(res$cv[res$cv$split == 2, ]), 4)
})

test_that("predictions have one row per split, response and test row", {
  d <- madeup_dataset()
  res <- evaluate_splits(d$x, d$y, two_splits(), mean_fit, mean_predict,
                         keep_predictions = TRUE)
  expect_equal(nrow(res$predictions), 2 * 2 * 10)
  p <- res$predictions[res$predictions$split == 1
      & res$predictions$response == "Y2", ]
  expect_equal(p$row_id, 41:50)
  expect_equal(p$y, d$y$Y2[41:50])
  expect_null(res$cv)
})

test_that("a long data frame with extra columns is kept, and split is passed", {
  d <- madeup_dataset()
  long_predict <- function(fit, new_x, split) {
    n <- nrow(new_x)
    data.frame(response = rep(c("Y1", "Y2"), each = n),
               pred = rep(fit$means, each = n), lower = -1, upper = 1,
               seen_split = split)
  }
  res <- evaluate_splits(d$x, d$y, two_splits(), mean_fit, long_predict,
                         keep_predictions = TRUE)
  expect_true(all(c("lower", "upper") %in% names(res$predictions)))
  expect_equal(unique(res$predictions$seen_split
                      [res$predictions$split == 2]), 2)
})

test_that("the split number reaches fit_model when it has a split argument", {
  d <- madeup_dataset()
  seen <- c()
  split_fit <- function(x, Y, split) {
    seen <<- c(seen, split)
    mean_fit(x, Y)
  }
  evaluate_splits(d$x, d$y, two_splits(), split_fit, mean_predict)
  expect_equal(seen, c(1, 2))
})

test_that("wrong prediction shape gives an error", {
  d <- madeup_dataset()
  bad_predict <- function(fit, new_x) matrix(0, nrow = 3, ncol = 2,
                dimnames = list(NULL, c("Y1", "Y2")))
  expect_error(evaluate_splits(d$x, d$y, two_splits(),
                mean_fit, bad_predict),"n_test")
})

test_that("a label prints the progress in percent on one line", {
  d <- madeup_dataset()
  out <- paste(capture.output(
    evaluate_splits(d$x, d$y, two_splits(), mean_fit, mean_predict,
                    label = "mean / random")), collapse = "")
  expect_match(out, "mean / random: 50%", fixed = TRUE)
  expect_match(out, "mean / random: 100%", fixed = TRUE)
  expect_equal(lengths(regmatches(out, gregexpr("\r", out, fixed = TRUE))), 2)
  expect_silent(evaluate_splits(d$x, d$y, two_splits(), mean_fit, mean_predict))
})
