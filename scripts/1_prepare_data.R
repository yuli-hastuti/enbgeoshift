# Check the data
devtools::load_all(quiet = TRUE)
cfg <- yaml::read_yaml("config/protocol.yml")
d <- read_data(cfg$data$path, predictors = unlist(cfg$data$predictors),
               responses = unlist(cfg$data$responses), sheet = cfg$data$sheet)
groups <- generate_geom_groups(d$x, unlist(cfg$data$geometry_variables))
stopifnot(length(unique(groups)) == 12, all(table(groups) == 64))
cat("Rows:", nrow(d$x), " Groups:", length(unique(groups)),
    " MD5:", unname(tools::md5sum(cfg$data$path)), "\n")
