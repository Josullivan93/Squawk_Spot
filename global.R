# global.R
if (!require("pacman")) {
  install.packages("pacman")
  library(pacman)
}

p_load(
  # Web & UI
  shiny, shinyjs, plotly,
  # Data Manipulation & Paths
  dplyr, tidyr, lubridate, data.table, here, zoo, matrixStats, stringr,
  # Audio / Signal Processing
  tuneR, seewave, signal
)

# Load helper functions
source("helper.R")

# Output directory and mid-session resume state path
output_dir <- here("Output")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
session_state_path <- file.path(output_dir, "blind_session_state.rds")