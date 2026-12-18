madeup_dataset <- function() {
  withr::with_seed(1, {
    x <- data.frame(a = rnorm(50), b = rnorm(50))
    y <- data.frame(Y1 = x$a + rnorm(50, sd = 0.1),
                    Y2 = x$b + rnorm(50, sd = 0.1))
  })
  list(x = x, y = y)
}

# Made-up data with 5 groups of 10 rows, defined by column g
madeup_group_dataset <- function() {
  d <- madeup_dataset()
  d$x$g <- rep(1:5, each = 10)
  d
}

# Block and key names must match config/protocol.yml.
madeup_config <- function() {
  list(
    setting_version = "test",
    methods = c("ols", "ridge", "rf", "et", "xgboost", "bart"),
    num_threads = 1,
    seeds = list(random_split_train_test = 2026, inner_cv_folds = 3026,
                 cv_model_fit = 4000, cv_model_final_fit = 5000,
                 model_fit_predictive = 6000),
    random_evaluation = list(number_of_runs = 2, train_proportion = 0.8),
    inner_cv = list(number_of_folds = 5),
    data = list(geometry_variables = "g"),
    ridge = list(lambda_max = 100, lambda_min = 1e-4, number_of_lambda = 20),
    rf = list(num_trees = 50, mtry = 1:2, node_size_min = c(1, 5)),
    et = list(num_trees = 50, mtry = 1:2, node_size_min = c(1, 5),
              num_random_splits = c(1, 5)),
    xgboost = list(eta = c(0.1, 0.3), max_depth = 2, min_child_weight = c(1, 5),
                   subsample = 0.8, colsample_bytree = 0.8, nrounds = 20),
    bart = list(ntree = 20, k = c(1, 2), base = 0.95, power = 2, sigdf = 3,
                sigquant = 0.90, nskip = 100, ndpost = 200, nchain = 1,
                nthread = 1, interval_level = 0.95),
    statistical_test = list(reference_method = "bart",
                            random_split = "nadeau_bengio",
                            adjust = "holm",
                            holm_family = "method")
  )
}

xgb_toy <- function() {
  withr::local_seed(1)
  x <- data.frame(a = rnorm(60), b = rnorm(60))
  Y <- data.frame(Y1 = x$a + rnorm(60), Y2 = x$b + rnorm(60))
  list(x = x, Y = Y, folds = rep(1:5, length.out = 60))
}

# subsample = colsample_bytree = 1 removes randomness for xgb.train() checks.
xgb_grid_one <- function() grid_xgb(0.1, 2, 1, 1, 1)
xgb_params_one <- function() c(as.list(xgb_grid_one()[1, ]), nrounds = 20)
