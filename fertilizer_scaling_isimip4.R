# ============================================================================
# Fertilizer Scaling Script: ISIMIP4a/4b groups I and II
# ============================================================================
# Scales NPKGRIDS 2020 N application rates (aggregated to 0.5 degrees with
# CROPGRIDS harvested-area weights) by the ISIMIP4 5-crop time series.
# For ISIMIP3b group III, see fertilizer_scaling_isimip3b.R.
#
# Usage (from the repo root):
#   Rscript fertilizer_scaling_isimip4.R <crop> <run>
#   Rscript fertilizer_scaling_isimip4.R mai 4b-histsoc
# Runs are the names of isimip4_runs in fertilizer_scaling_isimip4_settings.R.
# Production (all crops x all runs, PIK cluster):
#   sbatch submit_fertilizer_scaling_isimip4.jcf
# ============================================================================

source("fertilizer_scaling_isimip4_settings.R")
source("fertilizer_scaling_common_functions.R")
source("fertilizer_scaling_isimip4_functions.R")

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2) {
  stop("Usage: Rscript fertilizer_scaling_isimip4.R <crop> <run>\n",
       "Runs: ", paste(names(isimip4_runs), collapse = ", "))
}
main_isimip4(args[1], args[2])
