# Run the Pollinia test suite from the repository root:  Rscript tests/run_tests.R
suppressPackageStartupMessages(library(testthat))
ROOT <- normalizePath(".")
if (!file.exists(file.path(ROOT, "R/utils.R"))) stop("Run from the repository root.")
source(file.path(ROOT, "R/utils.R"))
res <- as.data.frame(test_dir(file.path(ROOT, "tests/testthat"), reporter = "summary",
                              stop_on_failure = FALSE, env = environment()))
n_exp <- sum(res$nb); n_fail <- sum(res$failed); n_err <- sum(res$error); n_skip <- sum(res$skipped)
cat(sprintf("\nTest blocks: %d | expectations: %d | failed: %d | errors: %d | skipped: %d\n",
            nrow(res), n_exp, n_fail, n_err, sum(n_skip)))
utils::write.csv(data.frame(test_blocks = nrow(res), expectations = n_exp, failed = n_fail,
                            errors = sum(res$error), skipped = sum(n_skip), run = format(Sys.time(), "%Y-%m-%d %H:%M")),
                 file.path(ROOT, "outputs/tables/test_summary.csv"), row.names = FALSE)
if (n_fail == 0 && !any(res$error) && sum(n_skip) == 0) cat("ALL TESTS PASSED\n") else quit(status = 1)
