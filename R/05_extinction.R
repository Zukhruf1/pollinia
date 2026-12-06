# Pollinia — 05_extinction.R
# Co-extinction cascades with bipartite::second.extinct(): pollinators are
# removed either at random (100 replicates) or in decreasing order of degree
# (most-connected first); plants left without any partner go extinct.
# Robustness R (Memmott et al. 2004; Burgos et al. 2007) = area under the
# attack curve.

source("R/utils.R")

nets <- readRDS("data/processed/networks.rds")
struct <- utils::read.csv("outputs/tables/network_structure.csv")

rob <- list(); curves <- list()
for (n in names(nets)) {
  for (m in c("random", "degree")) {
    ec <- extinction_curve(nets[[n]], m, nrep = 100, seed = POLLINIA_SEED)
    rob[[length(rob) + 1]] <- data.frame(network = n, scenario = m, robustness = ec$robustness)
    curves[[length(curves) + 1]] <- cbind(network = n, scenario = m, ec$curve)
  }
}
rob <- do.call(rbind, rob)
curves <- do.call(rbind, curves)

wide <- reshape(rob, idvar = "network", timevar = "scenario", direction = "wide")
names(wide) <- sub("robustness.", "R_", names(wide), fixed = TRUE)
wide$R_drop <- wide$R_random - wide$R_degree
wide <- merge(wide, struct[, c("network", "connectance", "NODF", "H2", "Q")], by = "network")
wide <- wide[match(names(nets), wide$network), ]

wt <- stats::wilcox.test(wide$R_random, wide$R_degree, paired = TRUE, exact = FALSE)
cors <- do.call(rbind, lapply(c("connectance", "NODF", "H2", "Q"), function(v) {
  ct <- suppressWarnings(stats::cor.test(wide$R_degree, wide[[v]], method = "spearman", exact = FALSE))
  data.frame(metric = v, spearman_rho = unname(ct$estimate), p_value = ct$p.value)
}))
summary_tbl <- data.frame(
  networks = nrow(wide),
  R_random_median = stats::median(wide$R_random), R_degree_median = stats::median(wide$R_degree),
  n_degree_lower = sum(wide$R_degree < wide$R_random),
  wilcoxon_V = unname(wt$statistic), wilcoxon_p = wt$p.value)

utils::write.csv(wide, "outputs/tables/extinction_robustness.csv", row.names = FALSE)
utils::write.csv(curves, "outputs/tables/extinction_curves.csv", row.names = FALSE)
utils::write.csv(cors, "outputs/tables/extinction_correlations.csv", row.names = FALSE)
utils::write.csv(summary_tbl, "outputs/tables/extinction_summary.csv", row.names = FALSE)
print(summary_tbl, digits = 3); print(cors, digits = 3)
cat("05_extinction done\n")
