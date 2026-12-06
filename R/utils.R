# Pollinia — shared functions
# All pipeline scripts source this file. Nothing here reads or writes files
# except the explicit I/O helpers at the bottom.

suppressPackageStartupMessages({
  library(bipartite)
  library(igraph)
})

POLLINIA_SEED <- 20260301L

# ---------------------------------------------------------------------------
# Data
# ---------------------------------------------------------------------------

#' The 24 quantitative plant–pollinator networks shipped with `bipartite`.
NETWORK_META <- data.frame(
  network = c("Safariland", "barrett1987", "bezerra2009", "elberling1999",
              "inouye1988", "junker2013", "kato1990", "kevan1970",
              "memmott1999", "mosquin1967", "motten1982",
              "olesen2002aigrettes", "olesen2002flores", "olito2015",
              "ollerton2003", "schemske1978", "small1976", "vazarr",
              "vazcer", "vazllao", "vazmasc", "vazmasnc", "vazquec",
              "vazquenc"),
  location = c("Nahuel Huapi, Argentina", "Boreal forest, Canada",
               "Caatinga steppe, Brazil", "Arctic-alpine Sweden",
               "Snowy Mountains, Australia", "Meadows, Germany",
               "Beech forest, Kyoto, Japan", "Ellesmere Island, Canada",
               "Meadow near Bristol, UK", "Melville Island, Canada",
               "Piedmont North Carolina, USA",
               "Ile aux Aigrettes, Mauritius", "Flores, Azores",
               "Canadian Rockies, Canada", "Grassland, South Africa",
               "Urbana, Illinois, USA", "Mer Bleue peat bog, Canada",
               rep("Nahuel Huapi, Argentina", 7)),
  reference = c("Vazquez & Simberloff 2002, Am Nat 159:606",
                "Barrett & Helenurm 1987, Can J Bot 65:2036",
                "Bezerra et al. 2009, J Anim Ecol 78:1096",
                "Elberling & Olesen 1999, Ecography 22:314",
                "Inouye & Pyke 1988, Aust J Ecol 13:191",
                "Junker et al. 2013, Funct Ecol 27:329",
                "Kato et al. 1990, Contr Biol Lab Kyoto Univ 27:309",
                "Kevan 1970, PhD thesis, Univ. Alberta",
                "Memmott 1999, Ecol Lett 2:276",
                "Mosquin & Martin 1967, Can Field-Nat 81:201",
                "Motten 1986, Ecol Monogr 56:21",
                "Olesen et al. 2002, Divers Distrib 8:181",
                "Olesen et al. 2002, Divers Distrib 8:181",
                "Olito & Fox 2015, Oikos 124:428",
                "Ollerton et al. 2003, Ann Bot 92:807",
                "Schemske et al. 1978, Ecology 59:351",
                "Small 1976, Can Field-Nat 90:22",
                rep("Vazquez & Simberloff 2003, Ecol Lett 6:1077", 7)),
  stringsAsFactors = FALSE
)

clean_names <- function(x) {
  x <- gsub("[._:]+", " ", x)
  x <- gsub("[[:space:]]+", " ", x)
  trimws(x)
}

#' Load all 24 networks as integer matrices (rows = plants, cols = pollinators).
#' Duplicate names produced by cleaning are merged by summing.
load_networks <- function() {
  nets <- list()
  for (n in NETWORK_META$network) {
    e <- new.env()
    utils::data(list = n, package = "bipartite", envir = e)
    m <- as.matrix(get(n, envir = e))
    storage.mode(m) <- "double"
    # cosmetic cleaning only; never merge records (make.unique keeps the published rows/cols distinct)
    rownames(m) <- make.unique(clean_names(rownames(m)), sep = " #")
    colnames(m) <- make.unique(clean_names(colnames(m)), sep = " #")
    m <- m[rowSums(m) > 0, colSums(m) > 0, drop = FALSE]
    nets[[n]] <- m
  }
  nets
}

#' Long table of observed interactions.
networks_to_long <- function(nets) {
  do.call(rbind, lapply(names(nets), function(n) {
    m <- nets[[n]]
    idx <- which(m > 0, arr.ind = TRUE)
    data.frame(network = n,
               plant = rownames(m)[idx[, 1]],
               pollinator = colnames(m)[idx[, 2]],
               visits = m[idx],
               stringsAsFactors = FALSE)
  }))
}

# ---------------------------------------------------------------------------
# Network-level structure
# ---------------------------------------------------------------------------

#' Best-of-`reps` Beckett (2016) LPAwb+ modularity (Barber's bipartite Q).
beckett_modularity <- function(web, reps = 3) {
  best <- NULL
  for (r in seq_len(reps)) {
    res <- bipartite::LPA_wb_plus(web)
    if (is.null(best) || res$modularity > best$modularity) best <- res
  }
  best
}

#' Observed metrics plus null-model z-scores for one network.
#'   NODF  vs. curveball (fixed row & column degrees, binary)
#'   Q     vs. vaznull (Vazquez et al. 2007: fixed connectance, marginal totals approx.)
network_structure <- function(web, n_null_nodf = 100, n_null_q = 30, seed = POLLINIA_SEED) {
  set.seed(seed)
  bin <- (web > 0) * 1
  nl <- bipartite::networklevel(web, index = c("connectance", "weighted NODF", "H2"))
  # observed and null NODF computed with the same implementation (vegan, rows/cols sorted by degree)
  nl[["NODF"]] <- vegan::nestednodf(bin)$statistic[["NODF"]]
  q_obs <- beckett_modularity(web)$modularity

  sims <- stats::simulate(vegan::nullmodel(bin, "curveball"), nsim = n_null_nodf, burnin = 1000, seed = seed)
  nodf_null <- apply(sims, 3, function(z) vegan::nestednodf(z)$statistic[["NODF"]])

  r2 <- bipartite::nullmodel(web, N = n_null_q, method = "vaznull")
  q_null <- vapply(r2, function(z) {
    z <- z[rowSums(z) > 0, colSums(z) > 0, drop = FALSE]
    beckett_modularity(z)$modularity
  }, numeric(1))

  z <- function(obs, null) if (stats::sd(null) > 0) (obs - mean(null)) / stats::sd(null) else NA_real_
  data.frame(
    n_plants = nrow(web), n_pollinators = ncol(web), n_links = sum(bin),
    total_visits = sum(web),
    connectance = nl[["connectance"]],
    NODF = nl[["NODF"]], NODF_null_mean = mean(nodf_null), NODF_z = z(nl[["NODF"]], nodf_null),
    NODF_p = mean(nodf_null >= nl[["NODF"]]),
    wNODF = nl[["weighted NODF"]],
    H2 = nl[["H2"]],
    Q = q_obs, Q_null_mean = mean(q_null), Q_z = z(q_obs, q_null),
    Q_p = mean(q_null >= q_obs)
  )
}

# ---------------------------------------------------------------------------
# Link-prediction features
# ---------------------------------------------------------------------------

FEATURES <- c(
  "plant_deg_pct", "poll_deg_pct", "degree_product",
  "plant_str_pct", "poll_str_pct",
  "plant_btw_pct", "poll_btw_pct",
  "plant_dprime", "poll_dprime",
  "paths3_pct", "paths3_norm",
  "svd_pct", "latent2_dist",
  "same_module",
  "log_net_size", "log_plant_poll_ratio"
)

pct_rank <- function(x) if (length(x) <= 1) rep(0.5, length(x)) else (rank(x, ties.method = "average") - 1) / (length(x) - 1)

#' Species-level and pair-level features of a (partially observed) network.
#'
#' @param W     weighted matrix (plants x pollinators) containing ONLY the
#'              interactions the model is allowed to see; held-out links are 0.
#' @param pairs data.frame with integer columns `i` (plant row) and `j`
#'              (pollinator column) to describe.
#' @return data.frame with one row per pair and columns FEATURES.
pair_features <- function(W, pairs, module_reps = 1) {
  B <- (W > 0) * 1
  np <- nrow(B); na <- ncol(B)
  deg_p <- rowSums(B); deg_a <- colSums(B)
  str_p <- rowSums(W); str_a <- colSums(W)

  # betweenness on the bipartite graph (isolated nodes get 0)
  g <- igraph::graph_from_biadjacency_matrix(B)
  btw <- igraph::betweenness(g, normalized = TRUE)
  btw_p <- btw[seq_len(np)]; btw_a <- btw[np + seq_len(na)]

  # Bluthgen's d' (specialisation) on the observed sub-web
  dp <- rep(0, np); da <- rep(0, na)
  rp <- deg_p > 0; ca <- deg_a > 0
  if (sum(rp) > 1 && sum(ca) > 1) {
    sub <- W[rp, ca, drop = FALSE]
    dp[rp] <- bipartite::dfun(sub)$dprime
    da[ca] <- bipartite::dfun(t(sub))$dprime
  }

  # 3-paths plant -> pollinator' -> plant' -> pollinator (bipartite analogue of common neighbours)
  P3 <- B %*% t(B) %*% B
  P3_pct <- matrix(pct_rank(as.vector(P3)), np, na)
  denom <- outer(deg_p, deg_a)
  P3_norm <- ifelse(denom > 0, P3 / pmax(denom, 1), 0)

  # truncated SVD = latent-trait (Rohr et al. 2010) reconstruction
  k <- max(1, min(3, np - 1, na - 1))
  s <- svd(B, nu = k, nv = k)
  R <- s$u %*% diag(s$d[seq_len(k)], k, k) %*% t(s$v)
  R_pct <- matrix(pct_rank(as.vector(R)), np, na)
  if (length(s$d) >= 2 && k >= 2) {
    u2 <- pct_rank(s$u[, 2]); v2 <- pct_rank(s$v[, 2])
  } else {
    u2 <- rep(0.5, np); v2 <- rep(0.5, na)
  }

  # module co-membership (Beckett LPAwb+ on the observed sub-web)
  mod_p <- rep(NA_integer_, np); mod_a <- rep(NA_integer_, na)
  if (sum(rp) > 1 && sum(ca) > 1) {
    sub <- W[rp, ca, drop = FALSE]
    # LPAwb+ is stochastic: use a fixed local seed so modules depend only on the
    # graph, and restore the caller's RNG state afterwards
    old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
    on.exit(if (is.null(old_seed)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
    set.seed(POLLINIA_SEED)
    lp <- beckett_modularity(sub, reps = module_reps)
    mod_p[rp] <- lp$Row_labels
    mod_a[ca] <- lp$Col_labels
  }

  i <- pairs$i; j <- pairs$j
  pdp <- pct_rank(deg_p); pda <- pct_rank(deg_a)
  out <- data.frame(
    plant_deg_pct = pdp[i],
    poll_deg_pct = pda[j],
    degree_product = pdp[i] * pda[j],
    plant_str_pct = pct_rank(str_p)[i],
    poll_str_pct = pct_rank(str_a)[j],
    plant_btw_pct = pct_rank(btw_p)[i],
    poll_btw_pct = pct_rank(btw_a)[j],
    plant_dprime = dp[i],
    poll_dprime = da[j],
    paths3_pct = P3_pct[cbind(i, j)],
    paths3_norm = P3_norm[cbind(i, j)],
    svd_pct = R_pct[cbind(i, j)],
    latent2_dist = abs(u2[i] - v2[j]),
    same_module = as.integer(!is.na(mod_p[i]) & !is.na(mod_a[j]) & mod_p[i] == mod_a[j]),
    log_net_size = log(np * na),
    log_plant_poll_ratio = log(np / na)
  )
  out
}

# ---------------------------------------------------------------------------
# Candidate pairs and cross-validation folds
# ---------------------------------------------------------------------------

#' All observed links plus `neg_ratio` x as many unobserved pairs per network.
make_candidates <- function(nets, neg_ratio = 3, seed = POLLINIA_SEED) {
  set.seed(seed)
  do.call(rbind, lapply(names(nets), function(n) {
    m <- nets[[n]]
    pos <- which(m > 0, arr.ind = TRUE)
    neg <- which(m == 0, arr.ind = TRUE)
    n_neg <- min(nrow(neg), neg_ratio * nrow(pos))
    neg <- neg[sample.int(nrow(neg), n_neg), , drop = FALSE]
    data.frame(network = n,
               i = c(pos[, 1], neg[, 1]), j = c(pos[, 2], neg[, 2]),
               y = c(rep(1L, nrow(pos)), rep(0L, n_neg)),
               stringsAsFactors = FALSE)
  }))
}

#' Fold ids stratified by network x class.
stratified_folds <- function(strata, k, seed) {
  set.seed(seed)
  f <- integer(length(strata))
  for (s in unique(strata)) {
    idx <- which(strata == s)
    f[idx] <- sample(rep_len(seq_len(k), length(idx)))
  }
  f
}

#' Leak-free feature construction for one network.
#'
#' Test rows: features computed on the web with every test-fold link removed.
#' Training rows: split into `k_inner` parts; each part is described by the
#' web with the test links AND that part's links removed, so no training
#' example ever "sees" its own link either.
#'
#' @param web   full weighted matrix of the network
#' @param cand  candidate rows of this network (columns i, j, y)
#' @param is_test logical vector over cand
build_fold_features <- function(web, cand, is_test, k_inner = 5, seed = POLLINIA_SEED) {
  feats <- matrix(NA_real_, nrow(cand), length(FEATURES), dimnames = list(NULL, FEATURES))

  W_test <- web
  tp <- cand[is_test & cand$y == 1, ]
  W_test[cbind(tp$i, tp$j)] <- 0
  if (any(is_test)) feats[is_test, ] <- as.matrix(pair_features(W_test, cand[is_test, ]))

  tr <- which(!is_test)
  inner <- stratified_folds(cand$y[tr], k_inner, seed)
  for (f in seq_len(k_inner)) {
    rows <- tr[inner == f]
    W_in <- W_test
    hp <- cand[rows[cand$y[rows] == 1], ]
    W_in[cbind(hp$i, hp$j)] <- 0
    feats[rows, ] <- as.matrix(pair_features(W_in, cand[rows, ]))
  }
  as.data.frame(feats)
}

# ---------------------------------------------------------------------------
# Random forest (shared by the CV benchmark and the final model)
# ---------------------------------------------------------------------------

#' ranger probability forest; mtry chosen from {2,4,6} by out-of-bag Brier score.
fit_rf <- function(X, y, seed, importance = "none") {
  d <- data.frame(X, y = factor(y, levels = c(0, 1)))
  grid <- c(2L, 4L, 6L)
  errs <- vapply(grid, function(m) {
    ranger::ranger(y ~ ., d, num.trees = 300, mtry = m, min.node.size = 10,
                   probability = TRUE, seed = seed)$prediction.error
  }, 0)
  best <- grid[which.min(errs)]
  model <- ranger::ranger(y ~ ., d, num.trees = 500, mtry = best, min.node.size = 10,
                          probability = TRUE, importance = importance, seed = seed)
  list(model = model, mtry = best)
}
predict_rf <- function(fit, X) stats::predict(fit$model, data.frame(X))$predictions[, "1"]

# ---------------------------------------------------------------------------
# Metrics
# ---------------------------------------------------------------------------

auc_roc <- function(y, score) {
  # Mann-Whitney formulation (ties count 1/2)
  r <- rank(score, ties.method = "average")
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

average_precision <- function(y, score) {
  o <- order(score, decreasing = TRUE)
  y <- y[o]
  tp <- cumsum(y)
  prec <- tp / seq_along(y)
  sum(prec[y == 1]) / sum(y)
}

brier <- function(y, p) mean((p - y)^2)

roc_curve <- function(y, score, n_points = 200) {
  thr <- unique(stats::quantile(score, probs = seq(1, 0, length.out = n_points), names = FALSE))
  P <- sum(y == 1); N <- sum(y == 0)
  data.frame(
    fpr = c(0, vapply(thr, function(t) sum(score >= t & y == 0) / N, 0), 1),
    tpr = c(0, vapply(thr, function(t) sum(score >= t & y == 1) / P, 0), 1)
  )
}

pr_curve <- function(y, score, n_points = 200) {
  thr <- unique(stats::quantile(score, probs = seq(1, 0, length.out = n_points), names = FALSE))
  P <- sum(y == 1)
  d <- t(vapply(thr, function(t) {
    sel <- score >= t
    c(recall = sum(sel & y == 1) / P, precision = if (any(sel)) sum(sel & y == 1) / sum(sel) else 1)
  }, numeric(2)))
  d <- as.data.frame(d)
  d[d$recall > 0, , drop = FALSE]   # curve starts at the first recovered link
}

calibration_bins <- function(y, p, bins = 10) {
  b <- cut(p, breaks = seq(0, 1, length.out = bins + 1), include.lowest = TRUE)
  agg <- stats::aggregate(cbind(pred = p, obs = y) ~ b, FUN = mean)
  agg$n <- as.vector(table(b)[as.character(agg$b)])
  agg
}

# ---------------------------------------------------------------------------
# Co-extinction
# ---------------------------------------------------------------------------

#' Attack curve: fraction of pollinators removed vs. fraction of plants
#' still having at least one partner.
extinction_curve <- function(web, method = c("random", "degree"), nrep = 100, seed = POLLINIA_SEED) {
  method <- match.arg(method)
  set.seed(seed)
  ex <- if (method == "random") {
    bipartite::second.extinct(web, participant = "higher", method = "random",
                              nrep = nrep, details = FALSE)
  } else {
    bipartite::second.extinct(web, participant = "higher", method = "external",
                              ext.col = removal_order(web, "degree"))
  }
  R <- bipartite::robustness(ex)
  n_low <- nrow(web); n_high <- ncol(web)
  curve <- data.frame(
    removed = c(0, ex[, "no"] / n_high),
    plants_surviving = c(1, 1 - cumsum(ex[, "ext.lower"]) / n_low)
  )
  # second.extinct stops when one pollinator is left; removing it kills every remaining plant
  if (tail(curve$removed, 1) < 1) curve <- rbind(curve, data.frame(removed = 1, plants_surviving = 0))
  curve$plants_surviving <- pmax(0, curve$plants_surviving)
  list(curve = curve, robustness = R)
}

#' Pollinator removal order: "degree" = fixed most-connected-first sequence
#' (ties broken by total visits, then column order), "random" = seeded permutation.
removal_order <- function(web, scenario = c("degree", "random"), seed = POLLINIA_SEED) {
  scenario <- match.arg(scenario)
  if (scenario == "degree") return(order(-colSums(web > 0), -colSums(web), seq_len(ncol(web))))
  set.seed(seed)
  sample.int(ncol(web))
}

#' Step (1-based position in `ord`) at which each plant loses its last partner.
plant_death_step <- function(web, ord) {
  pos <- integer(ncol(web)); pos[ord] <- seq_along(ord)
  B <- web > 0
  vapply(seq_len(nrow(B)), function(p) max(pos[B[p, ]]), integer(1))
}
