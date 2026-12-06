# Pollinia — 04_learning_curve.R
# Data-efficiency analysis: Random Forest trained on 10%,20%,...,100% of the
# labelled training pairs (5 repetitions per fraction x 5 outer folds), always
# evaluated on the untouched outer test fold. Feature graphs are unchanged;
# only the number of labelled examples shrinks.

source("R/utils.R")
suppressPackageStartupMessages(library(ranger))

ff <- readRDS("data/processed/cv_features.rds")
tuning <- utils::read.csv("outputs/tables/tuning.csv")
fractions <- seq(0.1, 1, by = 0.1)
n_reps <- 5L

res <- list()
for (k in sort(unique(ff$outer))) {
  view <- ff[ff$outer == k, ]
  tr <- view[view$fold != k, ]; te <- view[view$fold == k, ]
  mtry <- tuning$rf_mtry[tuning$fold == k]
  for (f in fractions) for (r in seq_len(n_reps)) {
    seed <- POLLINIA_SEED + 1000L * k + 100L * r + round(f * 10)
    set.seed(seed)
    # stratified by network x class so every network stays represented
    strata <- paste(tr$network, tr$y)
    keep <- unlist(lapply(split(seq_len(nrow(tr)), strata), function(ix)
      ix[sample.int(length(ix), max(1L, round(f * length(ix))))]))
    d <- data.frame(tr[keep, FEATURES], y = factor(tr$y[keep], levels = c(0, 1)))
    m <- ranger(y ~ ., d, num.trees = 300, mtry = mtry, min.node.size = 10, probability = TRUE, seed = seed)
    p <- predict(m, te[, FEATURES])$predictions[, "1"]
    res[[length(res) + 1]] <- data.frame(fold = k, fraction = f, rep = r, n_train = length(keep),
                                         roc_auc = auc_roc(te$y, p), avg_precision = average_precision(te$y, p))
  }
  cat("fold", k, "done\n")
}
res <- do.call(rbind, res)

lc <- do.call(rbind, lapply(split(res, res$fraction), function(d) data.frame(
  fraction = d$fraction[1], n_train_mean = mean(d$n_train), n_runs = nrow(d),
  roc_auc_mean = mean(d$roc_auc), roc_auc_sd = stats::sd(d$roc_auc),
  avg_precision_mean = mean(d$avg_precision), avg_precision_sd = stats::sd(d$avg_precision))))
full_auc <- lc$roc_auc_mean[lc$fraction == 1]
lc$pct_of_full_auc <- 100 * lc$roc_auc_mean / full_auc

utils::write.csv(res, "outputs/tables/learning_curve_runs.csv", row.names = FALSE)
utils::write.csv(lc, "outputs/tables/learning_curve.csv", row.names = FALSE)
print(lc, digits = 3)
cat("04_learning_curve done\n")
