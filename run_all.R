# run_all.R ------------------------------------------------------------------
# One-click pipeline. Run from the project folder (setwd to it first, or open the
# folder as an RStudio project). Put online_retail_II.xlsx in data/, or set:
#   Sys.setenv(RETAIL_XLSX = "C:/Users/User/Desktop/online_retail_II.xlsx")
# -----------------------------------------------------------------------------
pkgs <- c("readxl", "dplyr", "stringr", "ggplot2", "survival", "survminer",
          "CLVTools", "shiny", "bslib", "DT")
to_install <- setdiff(pkgs, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install)

source("scripts/01_clean.R")
source("scripts/02_clv.R")
source("scripts/03_survival.R")

cat("\nPipeline finished. Launch the app with: shiny::runApp()\n")
