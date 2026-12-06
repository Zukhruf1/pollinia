# Pollinia — 03_link_prediction.R
# Leak-free link prediction across 24 networks.
#
# Protocol
#   * Candidates: every observed link + 3x as many unobserved pairs drawn from
#     the SAME network (no cross-network "impossible" negatives).
#   * Outer 5-fold CV stratified by network x class.
#   * Features for a test fold are computed on the web with all test links
#     deleted; features for training rows use an inner 5-fold edge drop-out,
#     so no example ever sees its own link (see build_fold_features()).
#   * Models: Random Forest (ranger), elastic-net logistic regression
#     (glmnet), SVM with RBF kernel (e1071); each tuned inside the training
#     fold only. Heuristic baselines need no training.
#   * Negative control: RF trained on labels permuted within network.

source("R/utils.R")
suppressPackageStartupMessages({
  library(parallel)
  library(ranger)
  library(glmnet)
  library(e1071)
  library(pROC)
})

K_OUTER <- 5L
nets <- readRDS("data/processed/networks.rds")
cand <- make_candidates(nets, neg_ratio = 3, seed = POLLINIA_SEED)
cand$fold <- stratified_folds(paste(cand$network, cand$y), K_OUTER, POLLINIA_SEED)
cand$row_id <- seq_len(nrow(cand))
cat(sprintf("Candidates: %d (%d links, %d non-links) in %d networks\n",
            nrow(cand), sum(cand$y), sum(1 - cand$y), length(nets)))

# ---------------------------------------------------------------------------
# 1. Fold-specific features (parallel over fold x network)
# ---------------------------------------------------------------------------
tasks <- expand.grid(fold = seq_len(K_OUTER), network = names(nets), stringsAsFactors = FALSE)
tasks <- tasks[order(-vapply(nets[tasks$network], length, 1)), ]  # big first

cl <- makeCluster(min(7L, detectCores() - 1L))
invisible(clusterEvalQ(cl, source("R/utils.R")))
feat_list <- parLapplyLB(cl, seq_len(nrow(tasks)), function(t, tasks, nets, cand) {
  k <- tasks$fold[t]; n <- tasks$network[t]
  cn <- cand[cand$network == n, ]
  X <- build_fold_features(nets[[n]], cn, cn$fold == k, k_inner = 5, seed = POLLINIA_SEED + k)
  cbind(row_id = cn$row_id, outer = k, X)
}, tasks = tasks, nets = nets, cand = cand)
stopCluster(cl)

fold_features <- do.call(rbind, feat_list)
fold_features <- merge(cand[, c("row_id", "network", "i", "j", "y", "fold")], fold_features, by = "row_id")
stopifnot(!anyNA(fold_features[, FEATURES]))
saveRDS(fold_features, "data/processed/cv_features.rds")
cat("Features built:", nrow(fold_features), "rows (", K_OUTER, "views per candidate)\n")

# ---------------------------------------------------------------------------
# 2. Model helpers (tuning uses training data only)
# ---------------------------------------------------------------------------
# fit_rf() / predict_rf() live in R/utils.R (shared with 03b_final_model.R)
fit_enet <- function(X, y, seed) {
  set.seed(seed)
  Xm <- as.matrix(X)
  foldid <- stratified_folds(y, 5, seed)
  fits <- lapply(c(0.1, 0.5, 0.9), function(a)
    cv.glmnet(Xm, y, family = "binomial", alpha = a, foldid = foldid, type.measure = "deviance"))
  best <- which.min(vapply(fits, function(f) min(f$cvm), 0))
  list(model = fits[[best]], alpha = c(0.1, 0.5, 0.9)[best])
}
predict_enet <- function(fit, X) as.vector(predict(fit$model, as.matrix(X), s = "lambda.min", type = "response"))

svm_score <- function(model, X) {
  pr <- predict(model, X, decision.values = TRUE)
  dv <- attr(pr, "decision.values")
  if (colnames(dv)[1] == "0/1") -dv[, 1] else dv[, 1]
}
fit_svm <- function(X, y, seed) {
  set.seed(seed)
  yf <- factor(y, levels = c(0, 1))
  # tune on a stratified 75/25 split of (at most 6000) training rows
  sub <- if (length(y) > 6000) sort(sample.int(length(y), 6000)) else seq_along(y)
  hold <- stratified_folds(y[sub], 4, seed) == 1
  grid <- expand.grid(cost = c(0.5, 2, 8), gamma = c(0.03, 0.1, 0.3))
  aucs <- apply(grid, 1, function(g) {
    m <- svm(X[sub[!hold], ], yf[sub[!hold]], kernel = "radial", cost = g[["cost"]],
             gamma = g[["gamma"]], scale = TRUE)
    auc_roc(y[sub[hold]], svm_score(m, X[sub[hold], ]))
  })
  best <- grid[which.max(aucs), ]
  model <- svm(X, yf, kernel = "radial", cost = best$cost, gamma = best$gamma, scale = TRUE)
  list(model = model, cost = best$cost, gamma = best$gamma)
}

# ---------------------------------------------------------------------------
# 3. Outer cross-validation
# ---------------------------------------------------------------------------
oof <- list(); fold_metrics <- list(); importance <- list(); tuning <- list()

for (k in seq_len(K_OUTER)) {
  view <- fold_features[fold_features$outer == k, ]
  tr <- view[view$fold != k, ]; te <- view[view$fold == k, ]
  Xtr <- tr[, FEATURES]; Xte <- te[, FEATURES]
  seed <- POLLINIA_SEED + k
  cat(sprintf("Fold %d: train %d / test %d\n", k, nrow(tr), nrow(te)))

  rf <- fit_rf(Xtr, tr$y, seed, importance = "permutation")
  en <- fit_enet(Xtr, tr$y, seed)
  sv <- fit_svm(Xtr, tr$y, seed)

  set.seed(seed)
  y_perm <- ave(tr$y, tr$network, FUN = function(v) v[sample.int(length(v))])
  rf_perm <- fit_rf(Xtr, y_perm, seed)

  scores <- list(
    "Random forest" = predict_rf(rf, Xte),
    "Elastic-net LR" = predict_enet(en, Xte),
    "SVM (RBF)" = svm_score(sv$model, Xte),
    "Baseline: degree product" = te$degree_product,
    "Baseline: 3-path count" = te$paths3_pct,
    "Baseline: SVD latent traits" = te$svd_pct,
    "Control: permuted labels (RF)" = predict_rf(rf_perm, Xte)
  )
  for (m in names(scores)) {
    p <- scores[[m]]
    oof[[length(oof) + 1]] <- data.frame(row_id = te$row_id, network = te$network,
                                         y = te$y, fold = k, model = m, score = p)
    fold_metrics[[length(fold_metrics) + 1]] <- data.frame(
      fold = k, model = m,
      roc_auc = auc_roc(te$y, p),
      avg_precision = average_precision(te$y, p),
      brier = if (m %in% c("Random forest", "Elastic-net LR")) brier(te$y, p) else NA_real_)
  }
  imp <- rf$model$variable.importance
  importance[[k]] <- data.frame(fold = k, feature = names(imp), importance = unname(imp))
  tuning[[k]] <- data.frame(fold = k, rf_mtry = rf$mtry, enet_alpha = en$alpha,
                            enet_lambda = en$model$lambda.min, svm_cost = sv$cost, svm_gamma = sv$gamma)
}

oof <- do.call(rbind, oof)
fold_metrics <- do.call(rbind, fold_metrics)
importance <- do.call(rbind, importance)
tuning <- do.call(rbind, tuning)

model_order <- unique(fold_metrics$model)
bench <- do.call(rbind, lapply(model_order, function(m) {
  d <- fold_metrics[fold_metrics$model == m, ]
  o <- oof[oof$model == m, ]
  data.frame(model = m,
             roc_auc_mean = mean(d$roc_auc), roc_auc_sd = stats::sd(d$roc_auc),
             avg_precision_mean = mean(d$avg_precision), avg_precision_sd = stats::sd(d$avg_precision),
             brier_mean = mean(d$brier), pooled_roc_auc = auc_roc(o$y, o$score))
}))
prevalence <- mean(cand$y)
cat(sprintf("\nPrevalence of links among candidates (= AP of a random ranking): %.3f\n", prevalence))
print(bench, digits = 3)

# paired DeLong tests on pooled out-of-fold predictions
roc_of <- function(m) { o <- oof[oof$model == m, ]; o <- o[order(o$row_id), ]; pROC::roc(o$y, o$score, quiet = TRUE, direction = "<") }
delong <- function(a, b) {
  t <- pROC::roc.test(roc_of(a), roc_of(b), method = "delong", paired = TRUE)
  data.frame(model_a = a, model_b = b, auc_a = as.numeric(pROC::auc(roc_of(a))),
             auc_b = as.numeric(pROC::auc(roc_of(b))), z = unname(t$statistic), p_value = t$p.value)
}
best_baseline <- bench$model[grepl("^Baseline", bench$model)][which.max(bench$roc_auc_mean[grepl("^Baseline", bench$model)])]
tests <- rbind(delong("Random forest", "Elastic-net LR"),
               delong("Random forest", "SVM (RBF)"),
               delong("Random forest", best_baseline))
print(tests, digits = 3)

# per-network RF performance (pooled across folds)
per_net <- do.call(rbind, lapply(split(oof[oof$model == "Random forest", ], oof$network[oof$model == "Random forest"]), function(o)
  data.frame(network = o$network[1], n_links = sum(o$y), n_candidates = nrow(o),
             roc_auc = auc_roc(o$y, o$score), avg_precision = average_precision(o$y, o$score),
             prevalence = mean(o$y))))
per_net <- per_net[order(-per_net$n_candidates), ]

imp_summary <- do.call(rbind, lapply(split(importance, importance$feature), function(d)
  data.frame(feature = d$feature[1], importance_mean = mean(d$importance), importance_sd = stats::sd(d$importance))))
imp_summary <- imp_summary[order(-imp_summary$importance_mean), ]

curves_roc <- do.call(rbind, lapply(model_order, function(m) { o <- oof[oof$model == m, ]; cbind(model = m, roc_curve(o$y, o$score)) }))
curves_pr <- do.call(rbind, lapply(model_order, function(m) { o <- oof[oof$model == m, ]; cbind(model = m, pr_curve(o$y, o$score)) }))
calib <- do.call(rbind, lapply(c("Random forest", "Elastic-net LR"), function(m) { o <- oof[oof$model == m, ]; cbind(model = m, calibration_bins(o$y, o$score)) }))

dir.create("outputs/models", showWarnings = FALSE, recursive = TRUE)
utils::write.csv(bench, "outputs/tables/benchmark.csv", row.names = FALSE)
utils::write.csv(fold_metrics, "outputs/tables/cv_metrics_by_fold.csv", row.names = FALSE)
utils::write.csv(tests, "outputs/tables/delong_tests.csv", row.names = FALSE)
utils::write.csv(per_net, "outputs/tables/per_network_auc.csv", row.names = FALSE)
utils::write.csv(imp_summary, "outputs/tables/feature_importance.csv", row.names = FALSE)
utils::write.csv(tuning, "outputs/tables/tuning.csv", row.names = FALSE)
utils::write.csv(curves_roc, "outputs/tables/roc_curves.csv", row.names = FALSE)
utils::write.csv(curves_pr, "outputs/tables/pr_curves.csv", row.names = FALSE)
utils::write.csv(calib, "outputs/tables/calibration.csv", row.names = FALSE)
utils::write.csv(data.frame(prevalence = prevalence, n_candidates = nrow(cand), n_links = sum(cand$y),
                            n_features = length(FEATURES), k_outer = K_OUTER),
                 "outputs/tables/cv_design.csv", row.names = FALSE)
saveRDS(oof, "outputs/models/oof_predictions.rds")
saveRDS(cand, "data/processed/candidates.rds")

cat("03_link_prediction done
")
