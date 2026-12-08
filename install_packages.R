# ==============================================================================
# Dependency Installer for Pleating Digital Shadow v0 (app_v6.R / app_v6_en.R)
# Run once in R or RStudio: source("install_packages.R")
# ==============================================================================

required_packages <- c(
  "shiny",
  "bslib",
  "ggplot2",
  "dplyr",
  "tidyr",
  "DT",
  "writexl",
  "rpart",
  "randomForest",
  "scales"
)

missing_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]

if (length(missing_packages) > 0) {
  message("Installing missing packages: ", paste(missing_packages, collapse = ", "))
  install.packages(missing_packages, dependencies = TRUE)
} else {
  message("All required packages are already installed.")
}

message("Done. Launch English app with shiny::runApp('app_v6_en.R') or Turkish app with shiny::runApp('app_v6.R').")
