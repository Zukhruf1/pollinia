# Pollinia — install the packages used by the pipeline, tests and app.
pkgs <- c("bipartite", "igraph", "vegan", "ranger", "glmnet", "e1071", "pROC",
          "ggplot2", "patchwork", "testthat",
          "shiny", "bslib", "plotly", "DT", "markdown", "rsconnect")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
ok <- vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
if (!all(ok)) stop("Failed to install: ", paste(pkgs[!ok], collapse = ", "))
cat("All", length(pkgs), "packages available.\n")
