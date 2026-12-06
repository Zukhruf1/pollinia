# Pollinia — 03b_final_model.R
# Final random forest for the app's live predictor.
#   * trained on all candidates, with training features built by the same
#     5-fold edge drop-out used in cross-validation (no row sees its own link);
#   * unobserved pairs are scored with features of the complete web, which is
#     leak-free for them because they have no link to leak.
# Performance claims come from 03_link_prediction.R, never from this model.

source("R/utils.R")
suppressPackageStartupMessages({ library(parallel); library(ranger) })
nets <- readRDS("data/processed/networks.rds")
cand <- readRDS("data/processed/candidates.rds")

cl <- makeCluster(min(7L, detectCores() - 1L))
invisible(clusterEvalQ(cl, source("R/utils.R")))
final_feats <- parLapplyLB(cl, names(nets)[order(-vapply(nets, length, 1))], function(n, nets, cand) {
  cn <- cand[cand$network == n, ]
  X_tr <- build_fold_features(nets[[n]], cn, rep(FALSE, nrow(cn)), k_inner = 5, seed = POLLINIA_SEED)
  web <- nets[[n]]
  allp <- expand.grid(i = seq_len(nrow(web)), j = seq_len(ncol(web)))
  allp <- allp[web[cbind(allp$i, allp$j)] == 0, ]
  X_un <- pair_features(web, allp)
  list(train = cbind(row_id = cn$row_id, X_tr), unobserved = cbind(network = n, allp, X_un))
}, nets = nets, cand = cand)
stopCluster(cl)

train_all <- do.call(rbind, lapply(final_feats, `[[`, "train"))
train_all <- merge(cand[, c("row_id", "y")], train_all, by = "row_id")
final_rf <- fit_rf(train_all[, FEATURES], train_all$y, POLLINIA_SEED)
unobs <- do.call(rbind, lapply(final_feats, `[[`, "unobserved"))
unobs$prob <- predict_rf(final_rf, unobs[, FEATURES])

saveRDS(final_rf$model, "outputs/models/final_rf.rds")
saveRDS(unobs, "data/processed/unobserved_pair_scores.rds")
cat("Final RF mtry:", final_rf$mtry, " unobserved pairs scored:", nrow(unobs), "\n")
cat("03b_final_model done\n")
