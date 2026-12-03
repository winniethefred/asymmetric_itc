# =============================================================================
# run_all.R
# Reproduces all tables, figures and in-text results of
#
#   Coleman, W. and Nautz, D. (2025): "Asymmetric Inflation Target Credibility",
#   Journal of International Money and Finance 157, 103382.
#
# Usage: set the working directory to the repository root and run
#   source("run_all.R")
# or, from a terminal in the repository root,
#   Rscript run_all.R
# Required packages are recorded in renv.lock; restore them with
#   renv::restore()
#
# Tables are written to tables/, figures to figures/. Numbers quoted in the
# text and footnotes are printed to the console.
# =============================================================================

if (!file.exists("run_all.R")) {
  stop("Please set the working directory to the repository root.")
}

source("codes/00_setup.R")
source("codes/01_data_prep.R")
source("codes/02_descriptives.R")
source("codes/03_figures.R")
source("codes/04_estimations.R")

# sessionInfo()
