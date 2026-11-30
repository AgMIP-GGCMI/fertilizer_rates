# PNG and NetCDF regression tests for the ISIMIP4 pipeline, following
# test-plot_diagnostics_regression.R: each test renders a maize run through
# the harness with both scaling methods enabled (so the relative method and
# the comparison PDF are covered), snapshots every produced PNG (testthat
# compares byte-for-byte and writes a .new.png next to any mismatch), and
# compares the first or last 3 time steps of each method's series output
# with the baselines in tests/testthat-slow/baselines/ at tolerance 0.
# Skips unless the ISIMIP4 inputs exist.

# expect_snapshot_file() requires testthat edition 3 (see
# test-plot_diagnostics_regression.R).
testthat::local_edition(3)

source(
  testthat::test_path("..", "..", "tools", "diagnostics_png_harness.R"),
  chdir = TRUE
)

# The "..", "testthat-slow" trick resolves under both test_dir and covr (see
# test-plot_diagnostics_regression.R).
baseline_dir <- testthat::test_path("..", "testthat-slow", "baselines")

render_isimip4_run <- function(crop, run_name) {
  # The settings' input paths default to ./data/..., relative to the repo root.
  withr::local_dir(testthat::test_path("..", ".."))
  skip_if_not(all(file.exists(isimip4_input_files(crop, isimip4_runs[run_name]))), "ISIMIP4 inputs not available")
  tmp <- tempfile(paste0("diagnostics-", run_name, "-"))
  dir.create(tmp, recursive = TRUE)
  # Production runs the lambda method only; the test enables both. Restored
  # when render_isimip4_run() returns (the calling test checks that).
  local_mocked_globals(isimip4_scaling_methods = c("relative", "lambda"))
  render_isimip4_diagnostics_to_png(tmp, crop, run_name)
  tmp
}

snapshot_all_pngs <- function(tmp_dir) {
  for (png in sort(list.files(tmp_dir, pattern = "\\.png$"))) {
    expect_snapshot_file(file.path(tmp_dir, png), name = png)
  }
}

# The first 3 time steps of the file, or the last 3 when last = TRUE, with the
# time axis's calendar attribute (NULL if it has none).
read_3_steps <- function(path, var_name, last = FALSE) {
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  time <- ncdf4::ncvar_get(nc, "time")
  idx <- if (last) (length(time) - 2):length(time) else 1:3
  list(
    data = ncdf4::ncvar_get(nc, var_name,
                            start = c(1, 1, idx[1]), count = c(-1, -1, 3)),
    lon  = ncdf4::ncvar_get(nc, "lon"),
    lat  = ncdf4::ncvar_get(nc, "lat"),
    time = time[idx],
    calendar = if (ncdf4::ncatt_get(nc, "time", "calendar")$hasatt) ncdf4::ncatt_get(nc, "time", "calendar")$value
  )
}

# Compares the 3 steps of each method's series file, <tmp>/nc-outputs/
# <round_subdir>/<method>/<out_pattern>, with its baseline. Both patterns take
# the method.
expect_isimip4_baselines <- function(tmp, round_subdir, out_pattern, baseline_pattern, last) {
  for (method in c("relative", "lambda")) {
    produced_path <- file.path(tmp, "nc-outputs", round_subdir, method, sprintf(out_pattern, method))
    baseline_path <- file.path(baseline_dir, sprintf(baseline_pattern, method))
    expect_true(file.exists(produced_path),
                label = sprintf("main_isimip4() produced %s output", method))
    obs <- read_3_steps(produced_path, "fertl_mai", last)
    exp <- read_3_steps(baseline_path, "fertl_mai")
    expect_equal(obs$data, exp$data, tolerance = 0,
                 label = sprintf("3 steps of %s data", method))
    expect_equal(obs$lon,  exp$lon,  tolerance = 0,
                 label = sprintf("%s lon coords", method))
    expect_equal(obs$lat,  exp$lat,  tolerance = 0,
                 label = sprintf("%s lat coords", method))
    expect_equal(obs$time, exp$time, tolerance = 0,
                 label = sprintf("%s time coords (3 steps)", method))
    expect_identical(exp$calendar, "365_day",
                     label = sprintf("%s baseline time calendar", method))
    expect_identical(obs$calendar, exp$calendar,
                     label = sprintf("%s time calendar", method))
  }
}

test_that("ISIMIP4 diagnostics PNGs and outputs match baselines for mai 4b-histsoc", {
  methods_before <- isimip4_scaling_methods
  tmp <- render_isimip4_run("mai", "4b-histsoc")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  expect_identical(isimip4_scaling_methods, methods_before)
  snapshot_all_pngs(tmp)
  expect_isimip4_baselines(
    tmp, file.path("isimip4b", "histsoc"),
    "n-fertilizer_mai_histsoc_%s_30arcmin_annual_1850_2021.nc",
    "n-fertilizer_mai_histsoc_%s_30arcmin_annual_2019_2021.nc", last = TRUE)
})

test_that("ISIMIP4 diagnostics PNGs and outputs match baselines for mai 4b-ssp1vlsoc-noadapt", {
  methods_before <- isimip4_scaling_methods
  tmp <- render_isimip4_run("mai", "4b-ssp1vlsoc-noadapt")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  expect_identical(isimip4_scaling_methods, methods_before)
  snapshot_all_pngs(tmp)
  expect_isimip4_baselines(
    tmp, file.path("isimip4b", "ssp1vlsoc-noadapt"),
    "n-fertilizer_mai_ssp1vl_%s_30arcmin_annual_2022_2100.nc",
    "n-fertilizer_mai_ssp1vl_%s_30arcmin_annual_2022_2024.nc", last = FALSE)
})
