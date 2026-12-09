# =============================================================================
# 00_setup.R
# Project : When does sharing information help or hurt? Multi-task SVM
# Course  : STAT*6801 - Statistical Learning
# Purpose : Shared settings. Every other script starts with source("code/00_setup.R").
#
# HOW TO RUN: open the project folder in RStudio (or setwd() to it) so that the
# working directory contains the folders code/, data/, results/, figures/.
# =============================================================================

# ---- packages ---------------------------------------------------------------
# Only ggplot2 is needed (for figures). Everything else is base R.
# 'parallel' ships with R. On Windows, mclapply runs on 1 core only.
pkgs <- c("ggplot2")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(parallel)

# ---- folders ----------------------------------------------------------------
for (d in c("results", "figures")) dir.create(d, showWarnings = FALSE)
# The CSV can sit either in data/ or directly in the project folder
DATA_FILE <- if (file.exists(file.path("data", "online_shoppers_intention.csv"))) {
  file.path("data", "online_shoppers_intention.csv")
} else "online_shoppers_intention.csv"
if (!file.exists(DATA_FILE)) stop("Cannot find online_shoppers_intention.csv - check the working directory")

# ---- global settings --------------------------------------------------------
SEED    <- 6801
N_CORES <- if (.Platform$OS.type == "windows") 1L else max(1L, detectCores() - 1L)

# Grid for the regularisation parameters (lambda). Same grid for every model so
# the comparison is fair. M-SVM tunes (lambda_shared, lambda_task) on a 2-D grid.
LAMBDA_GRID <- 10^seq(-4, 1, by = 0.5)    # 11 values (M-SVM: 11 x 11 = 121 pairs)
N_FOLDS     <- 5                          # folds for cross-validation
FACTR       <- 1e5                        # optimiser tolerance (smaller = more exact)

source(file.path("code", "01_functions.R"))
