test_that("all 24 networks load, with every published link preserved", {
  nets <- load_networks()
  expect_length(nets, 24)
  expect_setequal(names(nets), NETWORK_META$network)
  # independent count straight from the package data
  raw_links <- sum(vapply(NETWORK_META$network, function(n) {
    e <- new.env(); utils::data(list = n, package = "bipartite", envir = e)
    sum(as.matrix(get(n, envir = e)) > 0)
  }, numeric(1)))
  expect_equal(sum(vapply(nets, function(m) sum(m > 0), numeric(1))), raw_links)
  expect_equal(raw_links, 4352)
})

test_that("networks have no empty rows/columns, no duplicate names, non-negative counts", {
  nets <- load_networks()
  for (m in nets) {
    expect_true(all(rowSums(m) > 0)); expect_true(all(colSums(m) > 0))
    expect_false(anyDuplicated(rownames(m)) > 0); expect_false(anyDuplicated(colnames(m)) > 0)
    expect_true(all(m >= 0))
  }
})

test_that("processed interaction table and totals agree with the matrices", {
  nets <- readRDS(file.path(ROOT, "data/processed/networks.rds"))
  long <- utils::read.csv(file.path(ROOT, "data/processed/interactions.csv"))
  tot <- utils::read.csv(file.path(ROOT, "outputs/tables/dataset_totals.csv"))
  expect_equal(nrow(long), sum(vapply(nets, function(m) sum(m > 0), 1)))
  expect_equal(tot$interactions, nrow(long))
  expect_equal(tot$networks, 24)
  expect_equal(tot$plant_species, length(unique(long$plant)))
  expect_equal(tot$pollinator_species, length(unique(long$pollinator)))
  expect_equal(tot$total_visits, sum(long$visits))
})

test_that("pipeline code contains no hard-coded paths and no synthetic random traits", {
  src <- unlist(lapply(list.files(file.path(ROOT, "R"), full.names = TRUE, pattern = "\\.R$"), readLines))
  expect_false(any(grepl("setwd\\(", src)))
  expect_false(any(grepl("C:/Users", src, fixed = TRUE)))
  # random traits may only appear in the clearly labelled simulation script
  real <- unlist(lapply(setdiff(list.files(file.path(ROOT, "R"), full.names = TRUE, pattern = "\\.R$"),
                                file.path(ROOT, "R", "06_trait_simulation.R")), readLines))
  expect_false(any(grepl("runif\\(|rlnorm\\(", real)))
})
