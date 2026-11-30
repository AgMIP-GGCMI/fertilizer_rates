#!/usr/bin/env Rscript
# ============================================================================
# accept_diagnostics_baseline.R
# ============================================================================
# Accept the current PNG snapshots in tests/testthat-slow/_snaps/<name>/ as
# the new baseline. Run after intentionally changing diagnostic output, with
# the snapshot directory name as the required argument:
#   Rscript tools/accept_diagnostics_baseline.R plot_diagnostics_regression   # ISIMIP3b
#   Rscript tools/accept_diagnostics_baseline.R isimip4_png_regression        # ISIMIP4
# Can be invoked from any working directory — the repo root is resolved from
# the script's own path.
# ============================================================================

file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
repo_root <- if (length(file_arg) == 1) {
  normalizePath(file.path(dirname(sub("^--file=", "", file_arg)), ".."))
} else {
  # Interactive source() fallback.
  dirname(getwd())
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) {
  stop("Usage: Rscript tools/accept_diagnostics_baseline.R <snapshot directory name>, ",
       "e.g. plot_diagnostics_regression (ISIMIP3b) or isimip4_png_regression (ISIMIP4)",
       call. = FALSE)
}

library(testthat)
testthat::snapshot_accept(paste0(args[1], "/"), path = file.path(repo_root, "tests", "testthat-slow"))
