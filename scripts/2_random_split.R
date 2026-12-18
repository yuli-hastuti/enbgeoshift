# Repeated random 80/20 splits
devtools::load_all(quiet = TRUE)
# TRUE refits methods whose results already exist; run_all.R may set it
overwrite <- get0("overwrite", ifnotfound = FALSE)

cfg <- yaml::read_yaml("config/protocol.yml")
cfg$data$geometry_variables <- unlist(cfg$data$geometry_variables)
d <- read_data(cfg$data$path, predictors = unlist(cfg$data$predictors),
               responses = unlist(cfg$data$responses), sheet = cfg$data$sheet)
out_dir <- file.path("results", cfg$setting_version, "80_20_split")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

fitted <- FALSE
for (m in cfg$methods) {
  done <- file.exists(file.path(out_dir, paste0(m, "_all_results.csv")))
  if (done && !overwrite) {
    message("skip ", m, ": results exist")
    next
  }
  res <- tryCatch(run_random_evaluation(d$x, d$y, cfg, methods = m,
                                        keep_predictions = TRUE),
                  error = function(e) {
                    message("FAILED ", m, ": ", conditionMessage(e))
                    NULL
                  })
  if (!is.null(res)) {
    write_evaluation(res, out_dir, m)
    fitted <- TRUE
  }
}
# Session info describes the run that produced the results, not a re-run
if (fitted) {
  writeLines(capture.output(sessionInfo()),
             file.path(out_dir, "session_info.txt"))
}
