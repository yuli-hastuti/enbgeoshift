# Nearest geometry: local and global distance
devtools::load_all(quiet = TRUE)
# Tied nearest geometries: "mean" averages them, "last" keeps the highest id
tie <- "mean"

cfg <- yaml::read_yaml("config/protocol.yml")
geo_vars <- unlist(cfg$data$geometry_variables)
d <- read_data(cfg$data$path, predictors = unlist(cfg$data$predictors),
               responses = unlist(cfg$data$responses), sheet = cfg$data$sheet)
geo_dir <- file.path("results", cfg$setting_version, "geometry")
groups <- generate_geom_groups(d$x, geo_vars)

# Euclidean distance between standardised geometry profiles
geo <- stats::aggregate(d$x[, geo_vars], list(group = groups), mean)
stopifnot(nrow(geo) == 12, all(geo$group == 1:12))
D <- as.matrix(stats::dist(scale(geo[, geo_vars])))
diag(D) <- Inf
nn_set <- lapply(seq_len(nrow(D)), function(g) {
  which(abs(D[g, ] - min(D[g, ])) < 1e-8)
})
if (tie == "last") nn_set <- lapply(nn_set, max)

# difference in mean response to the nearest geometry
gm <- stats::aggregate(d$y, list(group = groups), mean)
utils::write.csv(gm, file.path(geo_dir, "geometry_mean_loads.csv"),
                 row.names = FALSE)
resp <- names(d$y)
y_nn <- t(sapply(nn_set, function(s) colMeans(gm[s, resp, drop = FALSE])))
delta <- abs(as.matrix(gm[, resp]) - y_nn)
colnames(delta) <- paste0("delta_", resp)

# global distance: group mean vs mean of all other groups (training data)
y_train <- t(sapply(geo$group, function(g) {
  colMeans(d$y[groups != g, resp, drop = FALSE])
}))
delta_g <- abs(as.matrix(gm[, resp]) - y_train)
nearest <- data.frame(group = geo$group,
                      nearest = sapply(nn_set, paste, collapse = "+"),
                      ties = lengths(nn_set),
                      d_nn = round(apply(D, 1, min), 10), delta,
                      D_y = sqrt(rowSums(delta^2)),
                      D_global = sqrt(rowSums(delta_g^2)))
utils::write.csv(nearest, file.path(geo_dir, "nearest_geometry.csv"),
                 row.names = FALSE)
print(cbind(nearest[, 1:3], round(nearest[, -(1:3)], 3)))

# Spearman correlation of each distance with BART error, bias and coverage
u <- utils::read.csv(file.path(geo_dir, "coverage",
                               "bart_uncertainty_by_split.csv"))
u <- u[u$method == "bart", ]
u$abs_bias <- abs(u$bias)
u$abs_z_mean <- abs(u$z_mean)
vars <- c("rmse", "abs_bias", "coverage", "abs_z_mean")
cors <- NULL
for (j in resp) {
  m <- merge(nearest, u[u$response == j, ], by.x = "group", by.y = "split")
  for (dist in c("d_nn", "D_y", "D_global")) for (v in vars) {
    ct <- suppressWarnings(stats::cor.test(m[[dist]], m[[v]],
                                           method = "spearman", exact = FALSE))
    cors <- rbind(cors, data.frame(response = j, distance = dist, variable = v,
                                   n = nrow(m), rho = unname(ct$estimate),
                                   p = ct$p.value))
  }
}
utils::write.csv(cors, file.path(geo_dir, "nearest_geometry_cor.csv"),
                 row.names = FALSE)
print(cbind(cors[, 1:4], round(cors[, 5:6], 3)))

# Figures
library(ggplot2)
fig_dir <- file.path("results", cfg$setting_version, "figures")
dir.create(fig_dir, showWarnings = FALSE)
theme_set(theme_bw(base_size = 11, base_family = "serif") +
            theme(panel.grid.minor = element_blank(),
                  strip.background = element_rect(fill = "grey92")))
save_figure <- function(p, name, width, height) {
  ggsave(file.path(fig_dir, paste0(name, ".pdf")), p,
         device = grDevices::cairo_pdf, width = width, height = height)
}
resp_lab <- c(Y1 = "Heating~load~(Y[1])", Y2 = "Cooling~load~(Y[2])")

# Mean load per geometry, arrows to nearest
gl <- do.call(rbind, lapply(resp, function(j) {
  to <- sapply(nn_set, function(s) mean(gm[s, j]))
  data.frame(response = resp_lab[[j]], group = geo$group, X1 = geo$X1,
             height = ifelse(geo$X5 == max(geo$X5), "Tall", "Low"),
             mean_y = gm[[j]],
             nn_X1 = sapply(nn_set, function(s) mean(geo$X1[s])), nn_y = to)
}))
gl$response <- factor(gl$response, levels = resp_lab)

# mutual nearest pairs get one double-headed arrow instead of two
partner <- vapply(nn_set, function(s) {
  if (length(s) == 1L) as.integer(s) else NA_integer_
}, integer(1))
partner_of_partner <- partner[partner]
mutual <- !is.na(partner_of_partner) & partner_of_partner == seq_along(partner)
gl$mutual <- rep(mutual, length(resp))
gl$partner <- rep(partner, length(resp))
nn_arrow <- function(rows, from, to, ends) {
  geom_segment(data = rows,
               aes(x = X1 + from * (nn_X1 - X1),
                   y = mean_y + from * (nn_y - mean_y),
                   xend = X1 + to * (nn_X1 - X1),
                   yend = mean_y + to * (nn_y - mean_y)),
               colour = "grey30", linewidth = 0.4, linetype = "dashed",
               arrow = arrow(length = unit(0.05, "inches"), type = "closed",
                             ends = ends))
}

p <- ggplot(gl, aes(X1, mean_y)) +
  nn_arrow(subset(gl, !mutual), 0, 0.85, "last") +
  nn_arrow(subset(gl, mutual & group < partner), 0.15, 0.85, "both") +
  geom_point(aes(fill = height, shape = height), size = 2.6) +
  geom_text(aes(label = group), family = "serif", size = 2.8, vjust = -1) +
  scale_fill_manual(values = c(Tall = "grey20", Low = "white"), name = NULL) +
  scale_shape_manual(values = c(Tall = 21, Low = 24), name = NULL) +
  facet_wrap(~ response, scales = "free_y", labeller = label_parsed) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  labs(x = "Relative compactness",
       y = expression("Mean load (kWh/"*m^2*")")) +
  theme(legend.position = "none")
save_figure(p, "geometry_means_nearest", 7.2, 3.8)

# Output difference to the nearest geometry and the training mean vs RMSE
long <- do.call(rbind, lapply(resp, function(j) {
  m <- merge(nearest, u[u$response == j, ], by.x = "group", by.y = "split")
  data.frame(response = resp_lab[[j]], group = m$group, D_y = m$D_y,
             D_global = m$D_global, rmse = m$rmse)
}))
long$response <- factor(long$response, levels = resp_lab)
rho_label <- function(rho, p) {
  p_txt <- ifelse(p < 0.001, "italic(p) < '0.001'",
                  sprintf("italic(p) == '%.3f'", p))
  sprintf("rho == '%.2f'*','~~%s", rho, p_txt)
}

plot_distance <- function(xvar, xlab) {
  lab <- cors[cors$distance == xvar & cors$variable == "rmse", ]
  lab$response <- factor(resp_lab[lab$response], levels = resp_lab)
  lab$label <- rho_label(lab$rho, lab$p)
  ggplot(long, aes(.data[[xvar]], rmse)) +
    geom_point(fill = "grey60", shape = 21, size = 2.4) +
    geom_text(aes(label = group), family = "serif", size = 2.6, hjust = 0,
              nudge_x = 0.4) +
    geom_text(data = lab, aes(x = -Inf, y = Inf, label = label), parse = TRUE,
              family = "serif", size = 2.6, hjust = -0.05, vjust = 1.5,
              inherit.aes = FALSE) +
    facet_wrap(~ response, scales = "free_y", labeller = label_parsed) +
    labs(x = xlab, y = "RMSE")
}
save_figure(plot_distance("D_y", "Output difference from nearest geometry"),
            "distance_vs_bart_error", 7.2, 3.8)
save_figure(plot_distance("D_global", "Output difference from training mean"),
            "global_distance_vs_bart_error", 7.2, 3.8)
