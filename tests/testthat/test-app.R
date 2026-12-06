app_dir <- file.path(ROOT, "shiny_app")
app_nets <- readRDS(file.path(app_dir, "data/networks.rds"))
app_exr <- utils::read.csv(file.path(app_dir, "data/extinction_robustness.csv"))

test_that("app bundle is in sync with the pipeline", {
  expect_identical(readLines(file.path(ROOT, "R/utils.R")), readLines(file.path(app_dir, "R/utils.R")))
  pairs <- readRDS(file.path(app_dir, "data/pairs.rds"))
  nets <- readRDS(file.path(app_dir, "data/networks.rds"))
  expect_equal(nrow(pairs), sum(vapply(nets, length, 1)))
  expect_equal(sum(pairs$observed), sum(vapply(nets, function(w) sum(w > 0), 1)))
  expect_true(all(pairs$prob >= 0 & pairs$prob <= 1))
})

test_that("live predictor reproduces the stored probability of an unrecorded pair", {
  pairs <- readRDS(file.path(app_dir, "data/pairs.rds"))
  shiny::testServer(app_dir, {
    w <- app_nets[["Safariland"]]
    pl <- rownames(w)[1]
    po <- colnames(w)[which(w[pl, ] == 0)[1]]
    session$setInputs(pred_net = "Safariland", pred_plant = pl, pred_poll = po)
    html <- paste(as.character(output$pred_card), collapse = " ")
    stored <- pairs$prob[pairs$network == "Safariland" & pairs$plant == pl & pairs$pollinator == po]
    expect_length(stored, 1)
    expect_match(html, "Not recorded")
    expect_match(html, formatC(stored, format = "f", digits = 3), fixed = TRUE)
  })
})

test_that("live predictor shows the out-of-fold probability for a recorded link", {
  pairs <- readRDS(file.path(app_dir, "data/pairs.rds"))
  shiny::testServer(app_dir, {
    w <- app_nets[["Safariland"]]
    pl <- rownames(w)[1]
    po <- colnames(w)[which(w[pl, ] > 0)[1]]
    session$setInputs(pred_net = "Safariland", pred_plant = pl, pred_poll = po)
    html <- paste(as.character(output$pred_card), collapse = " ")
    stored <- pairs$prob[pairs$network == "Safariland" & pairs$plant == pl & pairs$pollinator == po]
    expect_match(html, "Recorded interaction")
    expect_match(html, formatC(stored, format = "f", digits = 3), fixed = TRUE)
  })
})

test_that("extinction simulator returns a valid curve inside the app", {
  shiny::testServer(app_dir, {
    session$setInputs(ext_net = "Safariland", ext_scen = "degree", ext_nrep = 10, ext_seed = 1, ext_run = 1)
    r <- ext_res()
    expect_equal(r$net, "Safariland")
    expect_equal(r$ec$curve$plants_surviving[1], 1)
    expect_equal(length(r$death), nrow(app_nets[["Safariland"]]))
    x <- app_exr[app_exr$network == "Safariland", ]
    expect_equal(r$ec$robustness, x$R_degree, tolerance = 1e-12)
  })
})
