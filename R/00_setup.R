# =============================================================================
# 00_setup.R
# Italian Defensive Wealth & Regional Productivity
# -----------------------------------------------------------------------------
# Phase A — Environment setup.
# Run this FIRST. It installs every required package (only those still missing),
# loads them, fixes the global seed, and prints sessionInfo() for the appendix.
#
# Reproducibility: set.seed(42) is set here AND re-set at the top of every
# script that uses randomness. R >= 4.2 is assumed (developed on R 4.5.2).
# =============================================================================

## ---- 0. R version guard ------------------------------------------------------
if (getRversion() < "4.2.0") {
  stop("This project requires R >= 4.2. Detected: ", getRversion())
}

## ---- 1. Required packages ----------------------------------------------------
# Note: `readr` is part of the tidyverse but is listed explicitly in the brief,
# so we keep it in the vector; install.packages() de-duplicates harmlessly.
required_packages <- c(
  "haven",        # read Stata .dta (SHIW archive)
  "tidyverse",    # dplyr/ggplot2/tidyr/readr/purrr etc.
  "readr",        # CSV import (BOM-safe)
  "glmnet",       # Ridge / LASSO / Elastic Net
  "randomForest", # Bagging / Random Forests
  "gbm",          # Gradient Boosting
  "rpart",        # CART
  "rpart.plot",   # readable tree diagrams
  "MASS",         # LDA, stepwise
  "e1071",        # SVM / SVR
  "caret",        # CV folds, confusion matrices
  "iml",          # PDP, Shapley values
  "pROC",         # ROC / AUC
  "knitr",        # report tables
  "rmarkdown"     # knit 08_report.Rmd
)

## ---- 2. Install only what is missing -----------------------------------------
installed <- rownames(installed.packages())
to_install <- setdiff(required_packages, installed)

if (length(to_install) > 0) {
  message("Installing missing packages: ", paste(to_install, collapse = ", "))
  install.packages(to_install, repos = "https://cloud.r-project.org")
} else {
  message("All required packages already installed.")
}

## ---- 3. Load all packages ----------------------------------------------------
invisible(lapply(required_packages, function(p) {
  suppressPackageStartupMessages(
    library(p, character.only = TRUE)
  )
}))

## ---- 4. Global reproducibility -----------------------------------------------
# NB: caret/glmnet/randomForest/gbm all draw randomness; set.seed(42) is also
# re-declared locally in each modelling script immediately before the RNG is
# used, so sourcing scripts independently stays reproducible.
set.seed(42)

## ---- 5. Project paths (relative to project root) -----------------------------
# All scripts are sourced from the project root so these resolve consistently.
paths <- list(
  raw      = file.path("data", "raw"),
  stata    = file.path("data", "raw", "STATA"),
  clean    = file.path("data", "clean"),
  raw_rds  = file.path("data", "clean", "raw_rds"),
  figures  = file.path("output", "figures"),
  tables   = file.path("output", "tables"),
  models   = file.path("output", "models")
)
invisible(lapply(paths, function(p) if (!dir.exists(p)) dir.create(p, recursive = TRUE)))

## ---- 6. Session info for the report appendix ---------------------------------
cat("\n================ sessionInfo() ================\n")
print(sessionInfo())
cat("\nSetup complete. Seed fixed at 42.\n")
