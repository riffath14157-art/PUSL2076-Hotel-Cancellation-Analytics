# install_packages.R
# Run this ONCE before anything else. It installs the R packages the project needs.

needed <- c("tidyverse", "scales", "ranger", "pROC", "cluster",
            "shiny", "bslib", "plotly", "DT")

missing <- needed[!(needed %in% rownames(installed.packages()))]

if (length(missing) > 0) {
  message("Installing: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = "https://cloud.r-project.org")
} else {
  message("All packages are already installed.")
}

# quick check that everything loads
for (p in needed) {
  if (!requireNamespace(p, quietly = TRUE)) stop("Could not load package: ", p)
}
message("Setup finished. You can now run source('run_all.R')")
