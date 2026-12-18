# Spies record the row ids they receive (extra column `id` of x).
spy_on <- function() {
  seen <- new.env()
  seen$fit <- list()
  seen$pred <- list()
  seen$folds <- list()
  seen$fit_model <- function(x, Y, folds = NULL) {
    seen$fit[[length(seen$fit) + 1]] <- x$id
    seen$folds[[length(seen$folds) + 1]] <- folds
    list(means = colMeans(Y))
  }
  seen$predict_model <- function(fit, new_x) {
    seen$pred[[length(seen$pred) + 1]] <- new_x$id
    matrix(rep(fit$means, each = nrow(new_x)), nrow = nrow(new_x),
           dimnames = list(NULL, names(fit$means)))
  }
  seen
}

test_that("random splits: fit sees training rows, predict sees test rows", {
  d <- madeup_dataset()
  d$x$id <- seq_len(nrow(d$x))
  s <- generate_random_splits(n = 50, n_runs = 3, train_prop = 0.8, seed = 2026)
  f <- generate_inner_folds(s, k = 5, seed = 11)
  spy <- spy_on()
  evaluate_splits(d$x, d$y, s, spy$fit_model, spy$predict_model, folds = f)
  expect_length(spy$fit, length(s))
  for (r in seq_along(s)) {
    expect_setequal(spy$fit[[r]], s[[r]])
    expect_setequal(spy$pred[[r]], setdiff(1:50, s[[r]]))
    expect_length(spy$folds[[r]], length(s[[r]]))
    expect_true(all(spy$folds[[r]] %in% 1:5))
  }
})

test_that("geometry: the held-out group is never used for fitting or tuning", {
  d <- madeup_group_dataset()
  d$x$id <- seq_len(nrow(d$x))
  groups <- generate_geom_groups(d$x, "g")
  s <- generate_group_splits(groups)
  f <- generate_group_folds(groups, s)
  spy <- spy_on()
  evaluate_splits(d$x, d$y, s, spy$fit_model, spy$predict_model, folds = f)
  for (g in seq_along(s)) {
    expect_false(any(groups[spy$fit[[g]]] == g))
    expect_true(all(groups[spy$pred[[g]]] == g))
    # one inner fold per training group, numbered 1, ..., G - 1
    folds <- spy$folds[[g]]
    expect_identical(sort(unique(folds)), 1:4)
    expect_true(all(rowSums(table(folds, groups[spy$fit[[g]]]) > 0) == 1))
  }
})
