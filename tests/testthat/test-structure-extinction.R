test_that("network_structure returns valid metrics for Safariland", {
  nets <- load_networks()
  s <- network_structure(nets$Safariland, n_null_nodf = 20, n_null_q = 5)
  web <- nets$Safariland
  expect_equal(s$connectance, sum(web > 0) / length(web))
  expect_equal(s$NODF, vegan::nestednodf((web > 0) * 1)$statistic[["NODF"]])
  expect_true(s$NODF >= 0 && s$NODF <= 100)
  expect_true(s$H2 >= 0 && s$H2 <= 1)
  expect_true(s$Q > 0 && s$Q < 1)
  expect_true(is.finite(s$NODF_z) && is.finite(s$Q_z))
})

test_that("saved network-structure table covers all networks with valid ranges", {
  st <- utils::read.csv(file.path(ROOT, "outputs/tables/network_structure.csv"))
  expect_equal(nrow(st), 24)
  expect_true(all(st$connectance > 0 & st$connectance <= 1))
  expect_true(all(st$NODF >= 0 & st$NODF <= 100))
  expect_true(all(st$H2 >= 0 & st$H2 <= 1))
  expect_true(all(st$Q >= 0 & st$Q <= 1))
  expect_true(all(st$NODF_p >= 0 & st$NODF_p <= 1))
})

test_that("extinction curves are monotone, start at 1 and end at 0", {
  nets <- load_networks()
  for (m in c("random", "degree")) {
    ec <- extinction_curve(nets$Safariland, m, nrep = 20)
    expect_equal(ec$curve$plants_surviving[1], 1)
    expect_equal(tail(ec$curve$plants_surviving, 1), 0, tolerance = 1e-8)
    expect_true(all(diff(ec$curve$plants_surviving) <= 1e-12))
    expect_true(ec$robustness > 0 && ec$robustness < 1)
  }
})

test_that("a plant dies exactly when its last partner is removed", {
  web <- matrix(c(1, 0, 0,
                  1, 1, 0,
                  0, 0, 1), 3, 3, byrow = TRUE)
  ord <- removal_order(web, "degree")
  expect_equal(ord[1], 1)                               # pollinator 1 has the highest degree
  expect_equal(plant_death_step(web, ord), c(1, 2, 3))  # plant 2 survives until pollinator 2 goes
  expect_equal(plant_death_step(web, c(3, 2, 1)), c(3, 3, 1))
})

test_that("animation cascade agrees with bipartite::second.extinct (external degree order)", {
  nets <- load_networks()
  for (n in c("Safariland", "olesen2002flores", "schemske1978")) {
    web <- nets[[n]]
    ord <- removal_order(web, "degree")
    ex <- bipartite::second.extinct(web, participant = "higher", method = "external", ext.col = ord)
    steps <- plant_death_step(web, ord)
    k <- nrow(ex)  # second.extinct stops with one pollinator left
    expect_equal(as.vector(tabulate(steps, ncol(web)))[seq_len(k)], as.vector(ex[, "ext.lower"]), info = n)
  }
})

test_that("saved extinction results cover 24 networks and both scenarios", {
  ex <- utils::read.csv(file.path(ROOT, "outputs/tables/extinction_robustness.csv"))
  expect_equal(nrow(ex), 24)
  expect_true(all(ex$R_random > 0 & ex$R_random < 1))
  expect_true(all(ex$R_degree > 0 & ex$R_degree < 1))
})
