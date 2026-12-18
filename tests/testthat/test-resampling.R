# 100 random 80/20 splits of the 768 ENB2012 rows
splits_768 <- function(seed, n_runs = 100) {
  generate_random_splits(n = 768, n_runs = n_runs, train_prop = 0.8,
                         seed = seed)
}

test_that("same seed gives the same splits", {
  expect_identical(splits_768(2026), splits_768(2026))
})

test_that("different seeds give different splits", {
  expect_false(identical(splits_768(2026), splits_768(1)))
})

test_that("each split has the right size and valid row numbers", {
  s <- splits_768(2026)
  expect_length(s, 100)
  expect_true(all(lengths(s) == 614))
  expect_true(all(vapply(s, function(x) !anyDuplicated(x), logical(1))))
  expect_true(all(vapply(s, function(x) all(x >= 1 & x <= 768),
                         logical(1))))
})

test_that("generate_random_splits stops when the test set would be empty", {
  expect_error(generate_random_splits(n = 10, n_runs = 1, train_prop = 0.99,
                                      seed = 1),
               "training rows")
})

test_that("the global random state is not changed", {
  set.seed(1)
  before <- runif(1)
  set.seed(1)
  splits <- splits_768(2026, n_runs = 5)
  after <- runif(1)
  expect_identical(before, after)
})

test_that("folds contain 1 to k with sizes differing by at most one", {
  cvf <- generate_cv_folds(n = 23, k = 5, seed = 1)
  expect_equal(length(cvf), 23)
  expect_setequal(unique(cvf), 1:5)
  expect_lte(max(table(cvf)) - min(table(cvf)), 1)
})

test_that("the same seed gives the same folds, another seed different ones", {
  expect_identical(generate_cv_folds(50, 5, seed = 7),
                   generate_cv_folds(50, 5, seed = 7))
  expect_false(identical(generate_cv_folds(50, 5, seed = 7),
                         generate_cv_folds(50, 5, seed = 8)))
})

test_that("k outside 2 to n gives an error", {
  expect_error(generate_cv_folds(10, 1, seed = 1))
  expect_error(generate_cv_folds(3, 5, seed = 1))
})

test_that("inner folds: one fold vector per split, seed + r for split r", {
  s <- generate_random_splits(n = 50, n_runs = 3, train_prop = 0.8,
                              seed = 2026)
  f <- generate_inner_folds(s, k = 5, seed = 11)
  expect_length(f, 3)
  expect_identical(lengths(f), lengths(s))
  expect_identical(f[[2]], generate_cv_folds(40, 5, seed = 13))
})

test_that("groups are numbered in lexical order of the defining columns", {
  x <- data.frame(X1 = c(2, 1, 2, 1, 1), X2 = c("a", "b", "a", "a", "b"))
  expect_equal(generate_geom_groups(x, c("X1", "X2")), c(3, 2, 3, 1, 2))
  expect_error(generate_geom_groups(x, c("X1", "X9")), "X9")
})

test_that("group splits hold out each group once", {
  groups <- rep(1:4, times = c(3, 2, 3, 2))
  s <- generate_group_splits(groups)
  expect_length(s, 4)
  expect_identical(s[[2]], which(groups != 2))
  test_rows <- unlist(lapply(s, function(train) {
    setdiff(seq_along(groups), train)
  }))
  expect_identical(sort(test_rows), seq_along(groups))
  expect_error(generate_group_splits(c(1, 1, 3, 3, 4)))
})

test_that("group folds are the training groups, renumbered 1 to G - 1", {
  groups <- rep(1:4, each = 2)
  s <- generate_group_splits(groups)
  f <- generate_group_folds(groups, s)
  expect_identical(f[[2]], c(1L, 1L, 2L, 2L, 3L, 3L))  # groups 1, 3, 4
  expect_identical(lengths(f), lengths(s))
})
