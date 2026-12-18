# Figures for the geometry results.
devtools::load_all(quiet = TRUE)
library(ggplot2)
cfg <- yaml::read_yaml("config/protocol.yml")
root <- file.path("results", cfg$setting_version)
fig_dir <- file.path(root, "figures")
dir.create(fig_dir, showWarnings = FALSE)

theme_set(theme_bw(base_size = 10, base_family = "serif") +
            theme(panel.grid.minor = element_blank(),
                  strip.background = element_rect(fill = "grey92")))
resp_labels <- c("Heating~load~(Y[1])", "Cooling~load~(Y[2])")

# save figures
save_figure <- function(p, name, width, height) {
  ggsave(file.path(fig_dir, paste0(name, ".pdf")), p,
         device = grDevices::cairo_pdf, width = width, height = height)
}

# Spearman rho and p as a plotmath label
rho_label <- function(rho, p) {
  p_txt <- ifelse(p < 0.001, "italic(p) < '0.001'",
                  sprintf("italic(p) == '%.3f'", p))
  sprintf("rho == '%.2f'*','~~%s", rho, p_txt)
}
s <- utils::read.csv(file.path(root, "geometry", "coverage",
                               "bart_uncertainty_by_split.csv"))
s$resp <- factor(s$response, levels = c("Y1", "Y2"), labels = resp_labels)
level <- cfg$bart$interval_level

# Test RMSE per held-out geometry, per method and response (tree models)
labels <- c(bart = "BART", xgboost = "XGBoost", et = "Extra Trees",
            rf = "Random Forest")
res <- read_results(file.path(root, "geometry"))
res <- res[res$method %in% names(labels), ]
res$method <- factor(labels[res$method], levels = labels)
res$resp <- factor(res$response, levels = c("Y1", "Y2"), labels = resp_labels)

# grey shade per method
p <- ggplot(res, aes(factor(split), rmse, fill = method)) +
  geom_col(width = 0.78, colour = "black", linewidth = 0.25,
           show.legend = FALSE) +
  scale_fill_grey(start = 0.2, end = 0.9) +
  facet_grid(resp ~ method, scales = "free_y",
             labeller = labeller(resp = label_parsed)) +
  scale_x_discrete(breaks = c(1, 4, 8, 12)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.06))) +
  labs(x = "Held-out geometry", y = "RMSE") +
  theme(panel.grid.major.x = element_blank())
save_figure(p, "geometry_level_rmse", 5.2, 3.2)

# BART posterior predictive SD vs RMSE
lab <- do.call(rbind, lapply(split(s, s$resp), function(d) {
  ct <- suppressWarnings(stats::cor.test(d$sd_ppd, d$rmse, method = "spearman",
                                         exact = FALSE))
  data.frame(resp = d$resp[1], label = rho_label(ct$estimate, ct$p.value))
}))
p <- ggplot(s, aes(sd_ppd, rmse)) +
  geom_point(fill = "grey60", shape = 21, size = 2.6) +
  geom_text(aes(label = split), family = "serif", size = 2.8, nudge_x = 0.06,
            hjust = 0) +
  geom_text(data = lab, aes(x = -Inf, y = Inf, label = label), parse = TRUE,
            family = "serif", size = 3, hjust = -0.05, vjust = 1.3,
            inherit.aes = FALSE) +
  facet_wrap(~ resp, scales = "free", labeller = label_parsed) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(x = "Mean posterior predictive SD", y = "RMSE") +
  theme(legend.position = "bottom")
save_figure(p, "error_uncertainty", 7.2, 3.8)

# Coverage of the BART posterior predictive interval
p <- ggplot(s, aes(factor(split), coverage)) +
  geom_col(width = 0.74, colour = "black", linewidth = 0.3, fill = "grey60") +
  geom_hline(yintercept = level, linetype = "dashed") +
  annotate("text", x = Inf, y = level, label = "Nominal 95% coverage",
           hjust = 1.05, vjust = -0.4, size = 2.5) +
  geom_text(data = s[s$coverage == 0, ], aes(label = "0"), vjust = -0.4,
            family = "serif", size = 2.6) +
  facet_wrap(~ resp, ncol = 1, labeller = label_parsed) +
  scale_y_continuous(limits = c(0, 1.05), breaks = seq(0, 1, 0.2),
                     expand = expansion(mult = 0)) +
  labs(x = "Held-out geometry", y = "Empirical coverage") +
  theme(panel.grid.major.x = element_blank())
save_figure(p, "coverage_by_geometry", 7.2, 5.5)

# Failure cases: lowest RMSE, highest RMSE, largest |z_mean| of the rest
g <- stats::aggregate(rmse ~ split, data = s, FUN = mean)
g$abs_z <- stats::aggregate(abs(z_mean) ~ split, data = s, FUN = mean)[, 2]
success <- g$split[which.min(g$rmse)]
high <- g$split[which.max(g$rmse)]
rest <- !g$split %in% c(success, high)
shifted <- g$split[rest][which.max(g$abs_z[rest])]
groups <- c(success, high, shifted)
message("Geometries shown: ", paste(groups, collapse = ", "))

pr <- utils::read.csv(file.path(root, "geometry", "bart_predictions.csv"))
d <- pr[pr$split %in% groups, ]
d$obs <- stats::ave(d$y, d$split, d$response, FUN = seq_along)
roles <- c(": successful prediction", ": high-error failure",
           ": low-uncertainty failure")
d$group <- factor(d$split, levels = groups,
                  labels = paste0("Geometry ", groups, roles))
d$resp <- factor(d$response, levels = c("Y1", "Y2"), labels = resp_labels)
p <- ggplot(d, aes(obs)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey70", alpha = 0.5) +
  geom_line(aes(y = pred), colour = "black") +
  geom_point(aes(y = y), shape = 21, size = 1.4, stroke = 0.3,
             colour = "black", fill = "white") +
  facet_wrap(~ resp + group, ncol = 3, scales = "free_y",
             labeller = labeller(resp = label_parsed)) +
  labs(x = "Building within held-out geometry", y = "Load")
save_figure(p, "bart_failure_cases", 7.5, 5.4)
