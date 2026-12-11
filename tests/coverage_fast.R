# Compute test coverage of the support library files using covr and the
# fast test suite only.
#
# Usage: Rscript tests/coverage_fast.R [threshold]
#
# Where [threshold] is an optional integer/numeric percentage (0-100). If
# given, the script exits with status 1 when overall line coverage is
# below that value. Intended for CI use.
#
# Run from the repo root.
#
# Scope: instruments the support library files that are sourced as part
# of the production runtime path or used by the PNG-regression and
# output-verification tooling.
# Excludes CLI scripts (fertilizer_scaling_isimip3b.R, fertilizer_scaling_isimip4.R, tools/render_isimip3b_diagnostics_png.R, tools/render_isimip4_diagnostics_png.R, tools/diagnostics_png_cli.R,
# tools/accept_diagnostics_baseline.R, tools/compare_netcdf_outputs.R, tools/regenerate_netcdf_baselines.R) because they execute at top level
# and can't be safely sourced into covr's evaluation env. Coverage of
# fertilizer_scaling_common_functions.R and fertilizer_scaling_isimip3b_functions.R
# is measured by tests/coverage.R, which also measures
# fertilizer_scaling_isimip4_functions.R, with both suites; here the ISIMIP4
# file is measured with the fast tests only.
#
# This is "fast" because only tests/testthat/ files are used; the slow
# PNG-regression suite (which is what exercises the PNG helpers
# end-to-end) is skipped, so tools/diagnostics_png_harness.R reports 0%.
# The plot-diagnostics helpers are covered only as far as the fast tests
# reach them, and tools/netcdf_compare.R by its own fast unit tests.

suppressPackageStartupMessages(library(testthat))

if (!requireNamespace("covr", quietly = TRUE)) {
  stop("covr is not installed. It is locked in renv.lock; run `renv::restore()`.")
}

source_files <- c(
  "fertilizer_scaling_common_settings.R",
  "fertilizer_scaling_isimip3b_settings.R",
  "fertilizer_scaling_isimip4_settings.R",
  "fertilizer_scaling_isimip4_functions.R",
  "fertilizer_scaling_plot_diagnostics_functions.R",
  "tools/diagnostics_png_harness.R",
  "tools/netcdf_compare.R"
)

missing <- source_files[!file.exists(source_files)]
if (length(missing) > 0) {
  stop(sprintf(
    "Run tests/coverage_fast.R from the repo root (missing: %s in %s)",
    paste(missing, collapse = ", "), getwd()))
}

args <- commandArgs(trailingOnly = TRUE)
threshold <- if (length(args) >= 1) as.numeric(args[[1]]) else NA_real_

helpers    <- list.files("tests/testthat", pattern = "^helper-.*\\.R$", full.names = TRUE)
tests_fast <- list.files("tests/testthat", pattern = "^test-.*\\.R$", full.names = TRUE)

# Bootstrap: fertilizer_scaling_common_functions.R and
# fertilizer_scaling_isimip3b_functions.R are loaded via test_files so
# main_isimip3b(), plot_diagnostics(), and friends are reachable from fast
# tests. Order matters — covr loads source_files first (instrumenting
# them into env), then test_files. common_functions.R's inner source() of
# fertilizer_scaling_plot_diagnostics_functions.R puts a plain copy in
# globalenv, but env-rooted lookups from instrumented callers find the
# instrumented copy in env first, so coverage counts accumulate
# correctly. fertilizer_scaling_isimip4_functions.R reaches the fast tests
# through source_files and calls the shared common_functions.R helpers only at
# run time, which is why fn_bootstrap can load after it.
fn_bootstrap <- c("fertilizer_scaling_common_functions.R", "fertilizer_scaling_isimip3b_functions.R")

cov <- covr::file_coverage(
  source_files = source_files,
  test_files   = c(helpers, fn_bootstrap, tests_fast)
)

print(cov)

pct <- covr::percent_coverage(cov, by = "line")
cat(sprintf("\nLine coverage (support files, fast tests): %.2f%%\n", pct))

# Per-line HTML report, gitignored. Skipped when DT/htmltools aren't
# available — those are covr::report()'s rendering deps, locked in
# renv.lock, so `renv::restore()` provides them.
if (requireNamespace("DT", quietly = TRUE) &&
    requireNamespace("htmltools", quietly = TRUE)) {
  covr::report(cov, file = "coverage_fast.html", browse = FALSE)
  cat("HTML report: coverage_fast.html\n")
} else {
  cat("HTML report skipped: DT and htmltools are not installed. They are locked in renv.lock; run `renv::restore()`.\n")
}

if (!is.na(threshold)) {
  if (pct < threshold) {
    cat(sprintf("FAIL: coverage %.2f%% is below threshold %.2f%%\n", pct, threshold))
    quit(status = 1)
  } else {
    cat(sprintf("OK: coverage %.2f%% meets threshold %.2f%%\n", pct, threshold))
  }
}

invisible(cov)
