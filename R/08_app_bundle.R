# Pollinia — 08_app_bundle.R
# Copy the results the Shiny app needs into shiny_app/data and build the
# per-pair lookup used by the interaction predictor.
#
#   observed links    -> out-of-fold RF probability (the link was hidden when scored)
#   unobserved pairs  -> final RF, features from the complete web (no link to leak)

source("R/utils.R")
app_data <- "shiny_app/data"
dir.create(app_data, showWarnings = FALSE, recursive = TRUE)
dir.create("shiny_app/R", showWarnings = FALSE, recursive = TRUE)
file.copy("R/utils.R", "shiny_app/R/utils.R", overwrite = TRUE)

tables <- c("dataset_summary.csv", "dataset_totals.csv", "network_structure.csv", "benchmark.csv",
            "cv_metrics_by_fold.csv", "delong_tests.csv", "per_network_auc.csv", "feature_importance.csv",
            "roc_curves.csv", "pr_curves.csv", "calibration.csv", "cv_design.csv", "tuning.csv",
            "learning_curve.csv", "extinction_robustness.csv", "extinction_curves.csv",
            "extinction_summary.csv", "extinction_correlations.csv", "trait_simulation.csv",
            "trait_simulation_importance.csv", "trait_simulation_design.csv")
stopifnot(all(file.copy(file.path("outputs/tables", tables), file.path(app_data, tables), overwrite = TRUE)))
file.copy("data/processed/networks.rds", file.path(app_data, "networks.rds"), overwrite = TRUE)
file.copy("outputs/models/final_rf.rds", file.path(app_data, "final_rf.rds"), overwrite = TRUE)

nets <- readRDS("data/processed/networks.rds")
cand <- readRDS("data/processed/candidates.rds")
ff <- readRDS("data/processed/cv_features.rds")
oof <- readRDS("outputs/models/oof_predictions.rds")

rf_oof <- oof[oof$model == "Random forest", c("row_id", "score")]
pos <- ff[ff$y == 1 & ff$outer == ff$fold, c("row_id", "network", "i", "j", FEATURES)]   # test-fold view
pos <- merge(pos, rf_oof, by = "row_id")
pos$observed <- TRUE; names(pos)[names(pos) == "score"] <- "prob"
un <- readRDS("data/processed/unobserved_pair_scores.rds")
un$observed <- FALSE

pairs <- rbind(pos[, c("network", "i", "j", "observed", "prob", FEATURES)],
               un[, c("network", "i", "j", "observed", "prob", FEATURES)])
pairs$plant <- NA_character_; pairs$pollinator <- NA_character_; pairs$visits <- 0
for (n in names(nets)) {
  r <- pairs$network == n
  pairs$plant[r] <- rownames(nets[[n]])[pairs$i[r]]
  pairs$pollinator[r] <- colnames(nets[[n]])[pairs$j[r]]
  pairs$visits[r] <- nets[[n]][cbind(pairs$i[r], pairs$j[r])]
}
stopifnot(nrow(pairs) == sum(vapply(nets, length, 1)), !anyNA(pairs$prob))
saveRDS(pairs, file.path(app_data, "pairs.rds"), compress = "xz")
cat("Pairs in predictor lookup:", nrow(pairs), "\n08_app_bundle done\n")
