# Runs scripts 1-7 from the package folder.
# refit = FALSE rebuilds tables and figures from the saved model results;
# TRUE refits all models (many hours) and overwrites them.
refit <- FALSE

run_script <- function(file) {
  message("== ", file)
  env <- new.env()
  env$overwrite <- refit
  source(file.path("scripts", file), local = env)
}

run_script("1_prepare_data.R")
if (refit) {
  run_script("2_random_split.R")
  run_script("3_logo_models.R")
}
for (file in c("4_stat_analysis.R", "5_figures.R", "6_nearest_geometry.R",
               "7_supplementary.R")) {
  run_script(file)
}
