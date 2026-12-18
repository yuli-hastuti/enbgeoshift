# Summary tables (CSV), Nadeau-Bengio test with Holm
devtools::load_all(quiet = TRUE)
cfg <- yaml::read_yaml("config/protocol.yml")
root <- file.path("results", cfg$setting_version)
designs <- c(random = "80_20_split", geometry = "geometry")
# set sizes for files written before n_train/n_test were stored
n <- nrow(read_data(cfg$data$path, predictors = unlist(cfg$data$predictors),
                    responses = unlist(cfg$data$responses),
                    sheet = cfg$data$sheet)$x)
n_train <- round(cfg$random_evaluation$train_proportion * n)
# as in generate_random_splits()
sizes <- list(random = c(n_train, n - n_train),
              geometry = c(n - n / 12, n / 12))
st <- cfg$statistical_test
# the manuscript tests BART against XGBoost only
pair <- c(st$reference_method, "xgboost")
dir.create(file.path(root, "tables"), showWarnings = FALSE)

# Tables model, "mean +- SD" per metric
labels <- c(ols = "Linear regression", ridge = "Ridge regression",
            rf = "Random Forest", et = "Extra Trees", xgboost = "XGBoost",
            bart = "BART")
manuscript_table <- function(sm, r2_digits) {
  sm <- sm[sm$method %in% names(labels), ]
  sm <- sm[order(sm$response, match(sm$method, names(labels))), ]
  pm <- function(m, s, d) sprintf(paste0("%.", d, "f \u00b1 %.", d, "f"), m, s)
  data.frame(Response = sm$response, Model = labels[sm$method],
             RMSE = pm(sm$rmse_mean, sm$rmse_sd, 3),
             MAE = pm(sm$mae_mean, sm$mae_sd, 3),
             R2 = pm(sm$r2_mean, sm$r2_sd, r2_digits), row.names = NULL)
}

for (d in names(designs)) {
  dir <- file.path(root, designs[[d]])
  res <- read_results(dir, n_train = sizes[[d]][1], n_test = sizes[[d]][2])
  sm <- summarise_runs(res)
  utils::write.csv(sm, file.path(root, "tables", paste0("summary_", d, ".csv")),
                   row.names = FALSE)
  tab <- manuscript_table(sm, r2_digits = c(random = 4, geometry = 3)[[d]])
  for (j in unique(tab$Response)) {
    tab_file <- paste0("table_", d, "_", tolower(j), ".csv")
    utils::write.csv(tab[tab$Response == j, -1],
                     file.path(root, "tables", tab_file),
                     row.names = FALSE, fileEncoding = "UTF-8")
  }
  if (d == "random" && all(pair %in% res$method)) {
    tests <- compare_methods(res[res$method %in% pair, ], st$reference_method,
                             test = st$random_split, adjust = st$adjust,
                             family = st$holm_family)
    utils::write.csv(tests, file.path(root, "tables", "tests_random.csv"),
                     row.names = FALSE)
  }

  pred_file <- file.path(dir, "bart_predictions.csv")
  if (file.exists(pred_file)) {
    s <- summarise_uncertainty(utils::read.csv(pred_file))
    cov_dir <- file.path(dir, "coverage")
    dir.create(cov_dir, showWarnings = FALSE)
    utils::write.csv(s, file.path(cov_dir, "bart_uncertainty_by_split.csv"),
                     row.names = FALSE)
    utils::write.csv(uncertainty_error_correlation(s, sd_col = "sd_ppd"),
                     file.path(cov_dir, "bart_uncertainty_correlation.csv"),
                     row.names = FALSE)
    utils::write.csv(coverage_error_correlation(s),
                     file.path(cov_dir, "bart_rmse_coverage_correlation.csv"),
                     row.names = FALSE)
  }
}

# mean RMSE per method: random vs geometry, and their ratio
r <- lapply(names(designs), function(d) {
  x <- read_results(file.path(root, designs[[d]]), sizes[[d]][1], sizes[[d]][2])
  a <- stats::aggregate(rmse ~ method + response, data = x, FUN = mean)
  names(a)[3] <- d
  a
})
ratio <- merge(r[[1]], r[[2]])
ratio$ratio <- ratio$geometry / ratio$random
utils::write.csv(ratio,
                 file.path(root, "tables", "rmse_random_vs_geometry.csv"),
                 row.names = FALSE)
