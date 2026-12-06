# Pollinia — 01_data.R
# Extract the 24 published plant–pollinator networks from the `bipartite`
# package, export them, and write a dataset summary.

source("R/utils.R")
dir.create("data/raw", showWarnings = FALSE, recursive = TRUE)
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)

nets <- load_networks()
stopifnot(length(nets) == 24)

for (n in names(nets)) utils::write.csv(nets[[n]], file.path("data/raw", paste0(n, ".csv")))
saveRDS(nets, "data/processed/networks.rds")

long <- networks_to_long(nets)
utils::write.csv(long, "data/processed/interactions.csv", row.names = FALSE)

summary_tbl <- merge(NETWORK_META, data.frame(
  network = names(nets),
  n_plants = vapply(nets, nrow, 1L),
  n_pollinators = vapply(nets, ncol, 1L),
  n_links = vapply(nets, function(m) sum(m > 0), 1),
  total_visits = vapply(nets, sum, 1)
), by = "network")
summary_tbl <- summary_tbl[match(NETWORK_META$network, summary_tbl$network), ]
utils::write.csv(summary_tbl, "outputs/tables/dataset_summary.csv", row.names = FALSE)

totals <- data.frame(
  networks = length(nets),
  interactions = nrow(long),
  plant_species = length(unique(long$plant)),
  pollinator_species = length(unique(long$pollinator)),
  plant_network_records = nrow(unique(long[, c("network", "plant")])),
  pollinator_network_records = nrow(unique(long[, c("network", "pollinator")])),
  total_visits = sum(long$visits)
)
utils::write.csv(totals, "outputs/tables/dataset_totals.csv", row.names = FALSE)
print(totals)
cat("01_data done\n")
