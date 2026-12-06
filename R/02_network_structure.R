# Pollinia — 02_network_structure.R
# Connectance, NODF nestedness, weighted NODF, H2' specialisation and
# Beckett (2016) LPAwb+ modularity for every network, with null-model
# z-scores (NODF: curveball, 100 nulls; Q: vaznull, 30 nulls).

source("R/utils.R")
library(parallel)

nets <- readRDS("data/processed/networks.rds")

cl <- makeCluster(min(7L, detectCores() - 1L))
on.exit(stopCluster(cl), add = TRUE)
clusterEvalQ(cl, source("R/utils.R"))
res <- parLapplyLB(cl, names(nets), function(n, nets) {
  cbind(network = n, network_structure(nets[[n]], n_null_nodf = 100, n_null_q = 30))
}, nets = nets)
res <- do.call(rbind, res)
res <- res[match(names(nets), res$network), ]

utils::write.csv(res, "outputs/tables/network_structure.csv", row.names = FALSE)
print(res[, c("network", "connectance", "NODF", "NODF_z", "H2", "Q", "Q_z")], digits = 3)
cat("02_network_structure done\n")
