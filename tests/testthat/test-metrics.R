test_that("auc_roc matches pROC and its boundary cases", {
  set.seed(2)
  y <- rbinom(500, 1, 0.3); s <- rnorm(500) + y
  expect_equal(auc_roc(y, s), as.numeric(pROC::auc(pROC::roc(y, s, quiet = TRUE, direction = "<"))), tolerance = 1e-10)
  expect_equal(auc_roc(c(0, 0, 1, 1), c(0.1, 0.2, 0.8, 0.9)), 1)
  expect_equal(auc_roc(c(0, 0, 1, 1), c(0.9, 0.8, 0.2, 0.1)), 0)
  expect_equal(auc_roc(c(0, 1, 0, 1), c(1, 1, 1, 1)), 0.5)
})

test_that("average precision: perfect ranking = 1, random ranking ~ prevalence", {
  expect_equal(average_precision(c(1, 1, 0, 0), c(4, 3, 2, 1)), 1)
  expect_equal(average_precision(c(0, 1), c(2, 1)), 0.5)
  set.seed(3)
  y <- rbinom(20000, 1, 0.25)
  expect_equal(average_precision(y, runif(20000)), 0.25, tolerance = 0.02)
})

test_that("Brier score and curves behave", {
  expect_equal(brier(c(1, 0), c(1, 0)), 0)
  expect_equal(brier(c(1, 0), c(0.5, 0.5)), 0.25)
  set.seed(4); y <- rbinom(300, 1, 0.4); s <- runif(300) + y
  rc <- roc_curve(y, s)
  expect_true(all(diff(rc$fpr) >= 0)); expect_true(all(diff(rc$tpr) >= 0))
  expect_equal(range(rc$fpr), c(0, 1)); expect_equal(range(rc$tpr), c(0, 1))
})

test_that("stratified folds are balanced within each stratum", {
  f <- stratified_folds(rep(c("a", "b"), c(50, 23)), 5, 1)
  expect_equal(as.vector(table(f[1:50])), rep(10, 5))
  expect_true(max(table(f[51:73])) - min(table(f[51:73])) <= 1)
})
