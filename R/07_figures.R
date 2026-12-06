# Pollinia — 07_figures.R
# Static figures for the README / report. Every number plotted is read from
# outputs/tables, so figures cannot drift from the results.

suppressPackageStartupMessages({ library(ggplot2); library(patchwork) })
dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
tab <- function(f) utils::read.csv(file.path("outputs/tables", f), stringsAsFactors = FALSE)

INK <- "#191919"; INK2 <- "#666666"; GRID <- "#e6e6e6"
MODEL_COLS <- c("Random forest" = "#257de0", "Elastic-net LR" = "#f47230", "SVM (RBF)" = "#00b894",
                "Baseline: degree product" = "#8c8c8c", "Baseline: 3-path count" = "#a6a6a6",
                "Baseline: SVD latent traits" = "#bfbfbf", "Control: permuted labels (RF)" = "#d9d9d9")
theme_pollinia <- function(base = 11) {
  theme_minimal(base_size = base) +
    theme(text = element_text(colour = INK), axis.text = element_text(colour = INK2),
          plot.title = element_text(face = "bold", size = base + 1),
          plot.subtitle = element_text(colour = INK2),
          panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = GRID, linewidth = 0.3),
          legend.position = "bottom", plot.title.position = "plot")
}
save <- function(p, f, w = 9, h = 5.5) ggsave(file.path("outputs/figures", f), p, width = w, height = h, dpi = 160, bg = "white")

# 1. Network structure vs null models ---------------------------------------
st <- tab("network_structure.csv")
st$network <- factor(st$network, levels = st$network[order(st$n_links)])
zl <- rbind(data.frame(network = st$network, metric = "Nestedness (NODF) vs curveball null", z = st$NODF_z),
            data.frame(network = st$network, metric = "Modularity (Q, LPAwb+) vs vaznull", z = st$Q_z))
p1 <- ggplot(zl, aes(z, network)) +
  annotate("rect", xmin = -1.96, xmax = 1.96, ymin = -Inf, ymax = Inf, fill = "#f2f2f2") +
  geom_vline(xintercept = 0, colour = INK2, linewidth = 0.3) +
  geom_point(colour = "#257de0", size = 2.4) +
  facet_wrap(~metric, scales = "free_x") +
  labs(title = "Network structure relative to null models",
       subtitle = "z-score per network (networks ordered by number of links); grey band = |z| < 1.96",
       x = "z-score", y = NULL) + theme_pollinia()
save(p1, "fig1_network_structure.png", 10, 7)

# 2. Benchmark ----------------------------------------------------------------
b <- tab("benchmark.csv"); prev <- tab("cv_design.csv")$prevalence
b$model <- factor(b$model, levels = rev(b$model))
pa <- ggplot(b, aes(roc_auc_mean, model, colour = model)) +
  geom_vline(xintercept = 0.5, linetype = "dashed", colour = INK2, linewidth = 0.3) +
  geom_errorbarh(aes(xmin = roc_auc_mean - roc_auc_sd, xmax = roc_auc_mean + roc_auc_sd), height = 0.2, linewidth = 0.6) +
  geom_point(size = 2.8) + geom_text(aes(label = sprintf("%.3f", roc_auc_mean)), nudge_y = 0.32, size = 3, colour = INK) +
  scale_colour_manual(values = MODEL_COLS, guide = "none") +
  labs(title = "ROC-AUC", subtitle = "mean ± SD over 5 outer folds; dashed = chance", x = NULL, y = NULL) + theme_pollinia()
pb <- ggplot(b, aes(avg_precision_mean, model, colour = model)) +
  geom_vline(xintercept = prev, linetype = "dashed", colour = INK2, linewidth = 0.3) +
  geom_errorbarh(aes(xmin = avg_precision_mean - avg_precision_sd, xmax = avg_precision_mean + avg_precision_sd), height = 0.2, linewidth = 0.6) +
  geom_point(size = 2.8) + geom_text(aes(label = sprintf("%.3f", avg_precision_mean)), nudge_y = 0.32, size = 3, colour = INK) +
  scale_colour_manual(values = MODEL_COLS, guide = "none") +
  labs(title = "Average precision", subtitle = sprintf("dashed = link prevalence (%.2f)", prev), x = NULL, y = NULL) +
  theme_pollinia() + theme(axis.text.y = element_blank())
save(pa + pb + plot_annotation(title = "Link prediction benchmark (leak-free 5-fold CV, 24 networks)",
                               theme = theme(plot.title = element_text(face = "bold", colour = INK))),
     "fig2_benchmark.png", 11, 5)

roc <- tab("roc_curves.csv"); roc <- roc[!grepl("^Control", roc$model), ]
roc$model <- factor(roc$model, levels = names(MODEL_COLS))
p2c <- ggplot(roc, aes(fpr, tpr, colour = model)) + geom_abline(linetype = "dashed", colour = INK2, linewidth = 0.3) +
  geom_line(linewidth = 0.8) + scale_colour_manual(values = MODEL_COLS, name = NULL) + coord_equal() +
  labs(title = "Pooled out-of-fold ROC curves", x = "False positive rate", y = "True positive rate") +
  theme_pollinia() + guides(colour = guide_legend(ncol = 2))
pr <- tab("pr_curves.csv"); pr <- pr[!grepl("^Control", pr$model), ]
pr$model <- factor(pr$model, levels = names(MODEL_COLS))
p2d <- ggplot(pr, aes(recall, precision, colour = model)) + geom_hline(yintercept = prev, linetype = "dashed", colour = INK2, linewidth = 0.3) +
  geom_line(linewidth = 0.8) + scale_colour_manual(values = MODEL_COLS, name = NULL) + coord_cartesian(ylim = c(0, 1)) +
  labs(title = "Pooled out-of-fold precision-recall curves", x = "Recall", y = "Precision") +
  theme_pollinia() + guides(colour = "none")
save(p2c + p2d, "fig3_roc_pr.png", 11, 5.5)

# 3. Feature importance --------------------------------------------------------
fi <- tab("feature_importance.csv")
fi$feature <- factor(fi$feature, levels = fi$feature[order(fi$importance_mean)])
p4 <- ggplot(fi, aes(importance_mean, feature)) +
  geom_col(fill = "#257de0", width = 0.65) +
  geom_errorbarh(aes(xmin = pmax(0, importance_mean - importance_sd), xmax = importance_mean + importance_sd), height = 0.25, colour = INK2) +
  labs(title = "Random forest permutation importance", subtitle = "mean ± SD across the 5 outer-fold models",
       x = "Decrease in accuracy when permuted", y = NULL) + theme_pollinia()
save(p4, "fig4_feature_importance.png", 8, 6)

# 4. Learning curve -------------------------------------------------------------
lc <- tab("learning_curve.csv")
p5 <- ggplot(lc, aes(fraction * 100, roc_auc_mean)) +
  geom_ribbon(aes(ymin = roc_auc_mean - roc_auc_sd, ymax = roc_auc_mean + roc_auc_sd), fill = "#257de0", alpha = 0.15) +
  geom_line(colour = "#257de0", linewidth = 0.9) + geom_point(colour = "#257de0", size = 2.2) +
  scale_x_continuous(breaks = seq(10, 100, 10)) +
  labs(title = "Learning curve (random forest)", subtitle = "ROC-AUC on untouched test folds; 5 folds x 5 repetitions per fraction, band = ±1 SD",
       x = "Labelled training pairs used (%)", y = "ROC-AUC") + theme_pollinia()
save(p5, "fig5_learning_curve.png", 8, 4.8)

# 5. Co-extinction --------------------------------------------------------------
ex <- tab("extinction_robustness.csv")
exl <- rbind(data.frame(network = ex$network, scenario = "Random removal", R = ex$R_random),
             data.frame(network = ex$network, scenario = "Most-connected first", R = ex$R_degree))
p6a <- ggplot(exl, aes(scenario, R, group = network)) + geom_line(colour = "#bfbfbf", linewidth = 0.4) +
  geom_point(aes(colour = scenario), size = 2.2) +
  scale_colour_manual(values = c("Random removal" = "#257de0", "Most-connected first" = "#f47230"), guide = "none") +
  labs(title = "Robustness R per network", subtitle = "lines join the same network", x = NULL, y = "Robustness R") + theme_pollinia()
cur <- tab("extinction_curves.csv")
big <- ex$network[which.max(st$n_links[match(ex$network, as.character(st$network))])]
cur <- cur[cur$network == big, ]
cur$scenario <- ifelse(cur$scenario == "random", "Random removal (mean of 100)", "Most-connected first")
p6b <- ggplot(cur, aes(removed, plants_surviving, colour = scenario)) + geom_step(linewidth = 0.8) +
  scale_colour_manual(values = c("Random removal (mean of 100)" = "#257de0", "Most-connected first" = "#f47230"), name = NULL) +
  labs(title = paste("Attack curves:", big), x = "Fraction of pollinators removed", y = "Fraction of plants surviving") + theme_pollinia()
save(p6a + p6b, "fig6_extinction.png", 11, 5)

# 6. Trait simulation -----------------------------------------------------------
ts <- tab("trait_simulation.csv")
ts$feature_set <- factor(ts$feature_set, levels = rev(ts$feature_set))
ts$arm <- ifelse(grepl("ninformative|noise", ts$feature_set), "Controls (no trait signal)", "Trait-matching traits")
p7 <- ggplot(ts, aes(roc_auc_mean, feature_set, colour = arm)) +
  geom_vline(xintercept = 0.5, linetype = "dashed", colour = INK2, linewidth = 0.3) +
  geom_errorbarh(aes(xmin = roc_auc_mean - roc_auc_sd, xmax = roc_auc_mean + roc_auc_sd), height = 0.2) +
  geom_point(size = 2.8) + geom_text(aes(label = sprintf("%.3f", roc_auc_mean)), nudge_y = 0.3, size = 3, colour = INK) +
  scale_colour_manual(values = c("Trait-matching traits" = "#257de0", "Controls (no trait signal)" = "#8c8c8c"), name = NULL) +
  labs(title = "Trait-matching positive control (simulated networks)",
       subtitle = "Random forest ROC-AUC, mean ± SD over 5 folds", x = "ROC-AUC", y = NULL) + theme_pollinia()
save(p7, "fig7_trait_simulation.png", 9, 4.5)

# 7. Per-network performance ------------------------------------------------------
pn <- tab("per_network_auc.csv")
p8 <- ggplot(pn, aes(n_candidates, roc_auc)) + geom_hline(yintercept = 0.5, linetype = "dashed", colour = INK2, linewidth = 0.3) +
  geom_point(colour = "#257de0", size = 2.4) + scale_x_log10() +
  geom_text(aes(label = network), size = 2.6, colour = INK2, vjust = -0.9, check_overlap = TRUE) +
  labs(title = "Random forest ROC-AUC by network", subtitle = "pooled out-of-fold predictions",
       x = "Candidate pairs in network (log scale)", y = "ROC-AUC") + theme_pollinia()
save(p8, "fig8_per_network_auc.png", 8, 5)
cat("07_figures done\n")
