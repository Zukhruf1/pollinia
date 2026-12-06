# Pollinia — run the complete pipeline from the published data to the app bundle.
#   Rscript run_all.R            # everything (~30-40 min on 8 cores)
#   Rscript run_all.R 3 7        # only steps 3..7
# Must be run from the repository root.

if (!file.exists("R/utils.R")) stop("Run from the repository root (folder containing run_all.R).")
args <- as.integer(commandArgs(trailingOnly = TRUE))
steps <- c("R/01_data.R", "R/02_network_structure.R", "R/03_link_prediction.R", "R/03b_final_model.R",
           "R/04_learning_curve.R", "R/05_extinction.R", "R/06_trait_simulation.R",
           "R/07_figures.R", "R/08_app_bundle.R", "R/09_report.R")
from <- if (length(args) >= 1) args[1] else 1L
to <- if (length(args) >= 2) args[2] else length(steps)

for (s in steps[from:to]) {
  t0 <- Sys.time()
  cat("\n==>", s, "\n")
  status <- system2(file.path(R.home("bin"), "Rscript"), s)
  if (status != 0) stop("Step failed: ", s)
  cat(sprintf("<== %s (%.1f min)\n", s, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
cat("\nPIPELINE OK\n")
