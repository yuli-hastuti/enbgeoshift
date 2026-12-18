# Generate ESM Tables S1-S4 (CSV) from saved results.
# Run after 4_stat_analysis.R and 6_nearest_geometry.R.
cfg <- yaml::read_yaml("config/protocol.yml")
root <- file.path("results", cfg$setting_version)
geo_dir <- file.path(root, "geometry")
out_dir <- file.path(root, "tables", "supplementary")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

write_table <- function(tab, name) {
  utils::write.csv(tab, file.path(out_dir, paste0(name, ".csv")),
                   row.names = FALSE)
}

# Table S1: BART summaries per held-out geometry
u <- utils::read.csv(file.path(geo_dir, "coverage",
                               "bart_uncertainty_by_split.csv"))
u <- u[order(u$response, u$split), ]
s1 <- u[c("response", "split", "rmse", "bias", "width", "sd_ppd", "coverage",
          "z_mean", "z_sd")]
write_table(s1, "table_S1_bart_by_geometry")

# Tables S2 and S4 read the LOGO results of all six models
methods <- c("ols", "ridge", "rf", "et", "xgboost", "bart")
res <- lapply(methods, function(m) {
  x <- utils::read.csv(file.path(geo_dir, paste0(m, "_all_results.csv")))
  x[order(x$held_out_geometry), ]
})

# Table S2: R2 per held-out geometry
s2 <- NULL
for (j in c("Y1", "Y2")) {
  w <- data.frame(response = j, geometry = 1:12)
  r2_col <- paste0("r2_", tolower(j))
  for (i in seq_along(methods)) w[[methods[i]]] <- res[[i]][[r2_col]]
  s2 <- rbind(s2, w)
}
write_table(s2, "table_S2_r2_by_geometry")

# Table S3: mean loads, nearest geometry and distances
nn <- utils::read.csv(file.path(geo_dir, "nearest_geometry.csv"))
gm <- utils::read.csv(file.path(geo_dir, "geometry_mean_loads.csv"))
s3 <- cbind(nn[c("group", "nearest")], mean_Y1 = gm$Y1, mean_Y2 = gm$Y2,
            nn[c("d_nn", "delta_Y1", "delta_Y2", "D_y", "D_global")])
write_table(s3, "table_S3_nearest_geometry")

# Table S4: spread of the RMSE across held-out geometries
rmse_spread <- function(rmse, geometry) {
  worst <- which.max(rmse)
  data.frame(median = stats::median(rmse), min = min(rmse), max = max(rmse),
             worst = geometry[worst], mean_without_worst = mean(rmse[-worst]))
}
s4 <- NULL
for (j in c("Y1", "Y2")) {
  rmse_col <- paste0("rmse_", tolower(j))
  for (i in seq_along(methods)) {
    s4 <- rbind(s4, data.frame(response = j, method = methods[i],
                               rmse_spread(res[[i]][[rmse_col]],
                                           res[[i]]$held_out_geometry)))
  }
}
write_table(s4, "table_S4_rmse_spread")
