toy_web <- function() {
  set.seed(1)
  m <- matrix(rpois(12 * 20, 0.8), 12, 20)
  m[m > 0 & runif(length(m)) < 0.3] <- 0
  for (j in which(colSums(m) == 0)) m[sample.int(nrow(m), 1), j] <- 1
  for (i in which(rowSums(m) == 0)) m[i, sample.int(ncol(m), 1)] <- 1
  stopifnot(all(rowSums(m) > 0), all(colSums(m) > 0))
  m
}

test_that("pair_features returns every feature, finite, on the expected scales", {
  web <- toy_web()
  pairs <- expand.grid(i = seq_len(nrow(web)), j = seq_len(ncol(web)))
  X <- pair_features(web, pairs)
  expect_identical(names(X), FEATURES)
  expect_equal(nrow(X), nrow(pairs))
  expect_false(anyNA(X)); expect_true(all(is.finite(as.matrix(X))))
  pct <- grep("_pct$|degree_product|latent2_dist|dprime", FEATURES, value = TRUE)
  expect_true(all(as.matrix(X[, pct]) >= 0 & as.matrix(X[, pct]) <= 1))
  expect_true(all(X$same_module %in% c(0, 1)))
})

test_that("degree and 3-path features are computed correctly", {
  web <- matrix(c(1, 1, 0,
                  0, 1, 1), 2, 3, byrow = TRUE)
  X <- pair_features(web, data.frame(i = c(1, 2), j = c(3, 1)))
  # plant 1 -> pollinator 2 -> plant 2 -> pollinator 3 : exactly one 3-path to (1,3)
  B <- (web > 0) * 1
  expect_equal((B %*% t(B) %*% B)[1, 3], 1)
  expect_equal(X$paths3_norm[1], 1 / (2 * 1))
})

test_that("features of a held-out link do not depend on that link (no leakage, deterministic)", {
  web <- toy_web()
  cand <- make_candidates(list(toy = web), neg_ratio = 2, seed = 3)
  cand$fold <- stratified_folds(paste(cand$y), 5, 3)
  is_test <- cand$fold == 1
  X1 <- build_fold_features(web, cand, is_test, k_inner = 5, seed = 9)

  # Delete the test links ourselves: if the builder hides them, test features are unchanged.
  web_hidden <- web
  tp <- cand[is_test & cand$y == 1, ]
  web_hidden[cbind(tp$i, tp$j)] <- 0
  X2 <- build_fold_features(web_hidden, cand, is_test, k_inner = 5, seed = 9)
  expect_equal(X1[is_test, ], X2[is_test, ])

  # Same for training rows: deleting ALL candidate links leaves every training feature unchanged
  # only if each training row was described without its own link.
  for (inner in 1:5) {
    tr <- which(!is_test)
    part <- tr[stratified_folds(cand$y[tr], 5, 9) == inner]
    web_part <- web_hidden
    pp <- cand[part[cand$y[part] == 1], ]
    web_part[cbind(pp$i, pp$j)] <- 0
    X3 <- build_fold_features(web_part, cand, is_test, k_inner = 5, seed = 9)
    expect_equal(X1[part, ], X3[part, ])
  }
})

test_that("positive control: a leaky builder is caught by the same check", {
  web <- toy_web()
  cand <- make_candidates(list(toy = web), neg_ratio = 2, seed = 3)
  cand$fold <- stratified_folds(paste(cand$y), 5, 3)
  is_test <- cand$fold == 1
  leaky <- function(w) pair_features(w, cand[is_test, ])   # uses the web as given: sees test links
  web_hidden <- web
  tp <- cand[is_test & cand$y == 1, ]
  web_hidden[cbind(tp$i, tp$j)] <- 0
  expect_false(isTRUE(all.equal(leaky(web), leaky(web_hidden))))
})

test_that("candidate negatives are real non-links of the same network", {
  nets <- readRDS(file.path(ROOT, "data/processed/networks.rds"))
  cand <- readRDS(file.path(ROOT, "data/processed/candidates.rds"))
  for (n in names(nets)) {
    cn <- cand[cand$network == n, ]
    v <- nets[[n]][cbind(cn$i, cn$j)]
    expect_true(all(v[cn$y == 1] > 0))
    expect_true(all(v[cn$y == 0] == 0))
    expect_equal(sum(cn$y), sum(nets[[n]] > 0))
    expect_lte(sum(cn$y == 0), 3 * sum(cn$y))
    expect_false(anyDuplicated(paste(cn$i, cn$j)) > 0)
  }
})

test_that("outer folds are stratified: every fold holds links from every network with >= 5 links", {
  cand <- readRDS(file.path(ROOT, "data/processed/candidates.rds"))
  for (n in unique(cand$network)) {
    cn <- cand[cand$network == n & cand$y == 1, ]
    if (nrow(cn) >= 5) expect_setequal(unique(cn$fold), 1:5)
  }
})

test_that("cross-validation feature table has one view per candidate and outer fold", {
  ff <- readRDS(file.path(ROOT, "data/processed/cv_features.rds"))
  cand <- readRDS(file.path(ROOT, "data/processed/candidates.rds"))
  expect_equal(nrow(ff), 5 * nrow(cand))
  expect_false(anyNA(ff[, FEATURES]))
})
