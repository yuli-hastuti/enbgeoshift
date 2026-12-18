#' Generate reproducible random train/test splits
#'
#' Draws `n_runs` random training sets of size `round(train_prop * n)` from
#' the row numbers `1:n`. The same `seed` always gives the same splits.
#'
#' @param n Number of observations.
#' @param n_runs Number of random splits.
#' @param train_prop Proportion of rows in each training set.
#' @param seed Integer seed for the random number generator.
#' @return A list of length `n_runs`;
#' each element holds sorted training row numbers.
#' @export
#' @examples
#' splits <- generate_random_splits(n = 768,
#' n_runs = 3, train_prop = 0.8, seed = 2026)
#' lengths(splits)
generate_random_splits <- function(n, n_runs, train_prop, seed) {
  stopifnot(
    n >= 2,
    n_runs >= 1,
    train_prop > 0,
    train_prop < 1
  )

  n_train <- round(train_prop * n)
  if (n_train < 1 || n_train >= n) {
    stop("generate_random_splits(): train_prop gives ", n_train,
         " training rows out of ", n, ".", call. = FALSE)
  }

  withr::with_seed(
    seed,
    lapply(seq_len(n_runs), function(r) sort(sample.int(n, n_train))),
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
}

#' Assign observations to cross-validation folds
#'
#' Folds have equal size up to one observation and are assigned at random.
#' The same `n`, `k` and `seed` always generate the same folds.
#'
#' @param n Number of in-sample observations.
#' @param k Number of folds.
#' @param seed Random seed.
#' @return Integer vector of length `n` with fold numbers 1 to `k`.
#' @export
generate_cv_folds <- function(n, k, seed) {
  stopifnot(k >= 2, k <= n)
  withr::with_seed(seed, sample(rep_len(seq_len(k), n)))
}

#' Generate inner cross-validation folds for every random split
#'
#' Split `r` gets folds from [generate_cv_folds()] with seed `seed + r`, so
#' every tuned method uses the same inner folds in the same split.
#'
#' @param splits List of training row numbers, e.g. from
#'   [generate_random_splits()].
#' @param k Number of inner folds.
#' @param seed Integer seed; split `r` uses `seed + r`.
#' @return A list as long as `splits`; element `r` holds one fold number per
#'   training row of split `r`.
#' @export
generate_inner_folds <- function(splits, k, seed) {
  lapply(seq_along(splits), function(r) {
    generate_cv_folds(length(splits[[r]]), k, seed + r)
  })
}
#' Number the geometry groups
#'
#' Rows with the same values in all `columns` form one group. Groups are
#' numbered 1, 2, ... in lexical order of the values of `columns`.
#'
#' @param x Data frame of predictors.
#' @param columns Names of the columns that define a geometry, e.g. X1-X5.
#' @return Integer vector of group numbers, one per row of `x`.
#' @export
generate_geom_groups <- function(x, columns) {
  missing_cols <- setdiff(columns, names(x))
  if (length(missing_cols) > 0) {
    stop("Columns not found: ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }
  g <- interaction(x[, columns, drop = FALSE], drop = TRUE, lex.order = TRUE)
  as.integer(factor(g))
}

#' Generate leave-one-group-out splits
#'
#' Split `g` holds out group `g`: its training set is every row of the other
#' groups. With groups numbered 1, ..., G, split number = held-out group.
#'
#' @param groups Integer vector of group numbers `1:G`, one per row, e.g. from
#'   [generate_geom_groups()].
#' @return A list of length G; element `g` holds the training row numbers.
#' @export
generate_group_splits <- function(groups) {
  ids <- sort(unique(groups))
  stopifnot(length(ids) >= 3,
            identical(as.numeric(ids), as.numeric(seq_along(ids))))
  lapply(ids, function(g) which(groups != g))
}

#' Generate leave-one-group-out inner folds
#'
#' Inside each split, every training group becomes one inner fold. Fold
#' numbers are renumbered 1, 2, ... within the split, because some functions
#' (e.g. `glmnet::cv.glmnet()`) need consecutive fold numbers.
#'
#' @param groups Integer vector of group numbers, one per row.
#' @param splits List of training row numbers, e.g. from
#'   [generate_group_splits()].
#' @return A list as long as `splits`; element `r` holds one fold number per
#'   training row of split `r`.
#' @export
generate_group_folds <- function(groups, splits) {
  lapply(splits, function(train) as.integer(factor(groups[train])))
}
