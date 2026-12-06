tab <- function(f) utils::read.csv(file.path(ROOT, "outputs/tables", f), stringsAsFactors = FALSE)

test_that("benchmark reports all models, baselines and the control with valid metrics", {
  b <- tab("benchmark.csv")
  expect_setequal(b$model, c("Random forest", "Elastic-net LR", "SVM (RBF)",
                             "Baseline: degree product", "Baseline: 3-path count",
                             "Baseline: SVD latent traits", "Control: permuted labels (RF)"))
  expect_true(all(b$roc_auc_mean > 0 & b$roc_auc_mean < 1))
  expect_true(all(b$avg_precision_mean > 0 & b$avg_precision_mean < 1))
  expect_equal(nrow(tab("cv_metrics_by_fold.csv")), 5 * 7)
})

test_that("negative control: permuted labels give chance-level performance", {
  b <- tab("benchmark.csv"); prev <- tab("cv_design.csv")$prevalence
  ctl <- b[b$model == "Control: permuted labels (RF)", ]
  expect_lt(abs(ctl$roc_auc_mean - 0.5), 0.05)
  expect_lt(abs(ctl$avg_precision_mean - prev), 0.05)
})

test_that("benchmark numbers recompute exactly from the saved out-of-fold predictions", {
  oof <- readRDS(file.path(ROOT, "outputs/models/oof_predictions.rds"))
  fm <- tab("cv_metrics_by_fold.csv")
  for (r in seq_len(nrow(fm))) {
    o <- oof[oof$model == fm$model[r] & oof$fold == fm$fold[r], ]
    expect_equal(auc_roc(o$y, o$score), fm$roc_auc[r], tolerance = 1e-9)
    expect_equal(average_precision(o$y, o$score), fm$avg_precision[r], tolerance = 1e-9)
  }
  cand <- readRDS(file.path(ROOT, "data/processed/candidates.rds"))
  # every candidate predicted exactly once per model
  for (m in unique(oof$model)) expect_setequal(oof$row_id[oof$model == m], cand$row_id)
})

test_that("learning curve covers 10 fractions x 5 folds x 5 repetitions", {
  runs <- tab("learning_curve_runs.csv"); lc <- tab("learning_curve.csv")
  expect_equal(nrow(runs), 10 * 5 * 5)
  expect_equal(sort(unique(round(runs$fraction, 1))), seq(0.1, 1, 0.1))
  expect_true(all(diff(lc$n_train_mean) > 0))
})

test_that("trait simulation: real trait matching is recovered, uninformative traits add nothing", {
  ts <- tab("trait_simulation.csv")
  get <- function(s) ts$roc_auc_mean[ts$feature_set == s]
  expect_gt(get("Traits only"), get("Uninformative traits only") + 0.1)
  expect_gt(get("Structure + traits"), get("Structure only") + 0.03)
  # uninformative species traits only act as species identifiers: no gain over structure
  expect_lt(abs(get("Structure + uninformative traits") - get("Structure only")), 0.02)
  # pair-level noise is the clean negative control
  expect_lt(abs(get("Pair-level noise only") - 0.5), 0.03)
})

test_that("final model and unobserved-pair scores exist and are probabilities", {
  m <- readRDS(file.path(ROOT, "outputs/models/final_rf.rds"))
  expect_s3_class(m, "ranger")
  u <- readRDS(file.path(ROOT, "data/processed/unobserved_pair_scores.rds"))
  nets <- readRDS(file.path(ROOT, "data/processed/networks.rds"))
  expect_equal(nrow(u), sum(vapply(nets, function(w) sum(w == 0), 1)))
  expect_true(all(u$prob >= 0 & u$prob <= 1))
})

test_that("every figure referenced in the README exists", {
  readme <- readLines(file.path(ROOT, "README.md"))
  figs <- regmatches(readme, regexpr("outputs/figures/[A-Za-z0-9_]+\\.png", readme))
  expect_gt(length(figs), 0)
  for (f in figs) expect_true(file.exists(file.path(ROOT, f)), info = f)
})
