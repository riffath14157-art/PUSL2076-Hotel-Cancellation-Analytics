# run_all.R
# Runs the whole analysis from start to finish.
# Make sure your working directory is the project folder (the one containing this file).

start <- Sys.time()
dir.create("data", showWarnings = FALSE)
dir.create("outputs/plots", showWarnings = FALSE, recursive = TRUE)

message("Step 1/4: data preparation")
source("scripts/01_data_prep.R")

message("Step 2/4: exploratory plots")
source("scripts/02_eda_visuals.R")

message("Step 3/4: classification models")
source("scripts/03_classification_models.R")

message("Step 4/4: clustering")
source("scripts/04_clustering.R")

mins <- round(as.numeric(difftime(Sys.time(), start, units = "mins")), 1)
message("Done in ", mins, " minutes. Results are in the outputs/ folder.")
message("Now start the web app with: shiny::runApp('app.R')")
