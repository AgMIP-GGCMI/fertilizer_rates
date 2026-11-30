# tests/testthat/test-main_isimip4.R
#
# main_isimip4() on a synthetic 2 x 1 grid with plotting mocked out.

setup_isimip4_fixture <- function(methods = c("relative", "lambda"), envir = parent.frame()) {
  tmp <- withr::local_tempdir(.local_envir = envir)
  fine_lon <- seq(0.025, by = 0.05, length.out = 20)
  fine_lat <- seq(0.025, by = 0.05, length.out = 10)
  dir.create(file.path(tmp, "npk")); dir.create(file.path(tmp, "cg"))
  make_grids_nc(file.path(tmp, "npk", "NPKGRIDSv1.08_maize.nc"), fine_lon, fine_lat,
                # The base map varies between cells so test_scaling's base-year correlation is defined.
                list(Nrate = matrix(rep(c(rep(120, 10), rep(100, 10)), 10), 20, 10)))
  make_grids_nc(file.path(tmp, "cg", "CROPGRIDSv1.08_maize.nc"), fine_lon, fine_lat,
                list(harvarea = matrix(1, 20, 10)))
  lon <- c(0.25, 0.75); lat <- 0.25
  # cell 1: ordinary lambda cell (TS(2020) = 50); cell 2: delayed anchor
  # (TS(2020) = 0.5 < 1; first year >= 1 in histsoc is 2021 with 1.5).
  hist <- array(c(40, 0.2,  45, 0.3,  50, 0.5,  55, 1.5), dim = c(2, 1, 4))
  fut  <- array(c(60, 1.6,  65, 1.8,  70, 2.0), dim = c(2, 1, 3))
  root <- file.path(tmp, "ts")
  for (d in c("histsoc", "fixsoc", "fut")) dir.create(file.path(root, d), recursive = TRUE)
  make_ts_nc(file.path(root, "histsoc", "n-fertilizer-5crops_histsoc_x_2018_2019.nc"),
             "c4ann_fertl", lon, lat, 2, 2018, hist[, , 1:2, drop = FALSE])
  make_ts_nc(file.path(root, "histsoc", "n-fertilizer-5crops_histsoc_x_2020_2021.nc"),
             "c4ann_fertl", lon, lat, 2, 2020, hist[, , 3:4, drop = FALSE])
  make_ts_nc(file.path(root, "histsoc", "n-fertilizer-5crops_histsoc_x_2018_2021.nc"),
             "c4ann_fertl", lon, lat, 4, 2018, hist)
  make_ts_nc(file.path(root, "fixsoc", "n-fertilizer-5crops_2021soc_x_2022_2024.nc"),
             "c4ann_fertl", lon, lat, 3, 2022, fut)
  make_ts_nc(file.path(root, "fut", "n-fertilizer-5crops_sspx_x_2022_2024.nc"),
             "c4ann_fertl", lon, lat, 3, 2022, fut)
  runs <- list(
    "t-histsoc" = list(root = "4b",
      inputs = list(list(file = "histsoc/n-fertilizer-5crops_histsoc_x_2018_2019.nc", years = 2018:2019),
                    list(file = "histsoc/n-fertilizer-5crops_histsoc_x_2020_2021.nc", years = 2020:2021)),
      outputs = list(
        list(template = "histsoc/n-fertilizer-5crops_histsoc_x_2018_2021.nc", years = 2018:2021, fixed_year = NA),
        list(template = "fixsoc/n-fertilizer-5crops_2021soc_x_2022_2024.nc", years = 2022:2024, fixed_year = 2021))),
    "t-fut" = list(root = "4b",
      inputs = list(list(file = "fut/n-fertilizer-5crops_sspx_x_2022_2024.nc", years = 2022:2024)),
      outputs = list(list(template = "fut/n-fertilizer-5crops_sspx_x_2022_2024.nc", years = 2022:2024, fixed_year = NA))))
  plot_calls <- new.env(); plot_calls$files <- character()
  local_mocked_globals(
    isimip4_npkgrids_path = file.path(tmp, "npk"),
    isimip4_cropgrids_path = file.path(tmp, "cg"),
    isimip4_ts_roots = list("4b" = root),
    isimip4_output_base_path = file.path(tmp, "out"),
    isimip4_anchor = list(root = "4b", file = "histsoc/n-fertilizer-5crops_histsoc_x_2018_2021.nc",
                          years = 2018:2021),
    isimip4_runs = runs,
    isimip4_scaling_methods = methods,
    plot_diagnostics = function(..., plot_file) plot_calls$files <- c(plot_calls$files, plot_file),
    plot_relative_lambda_comparison = function(..., plot_file) plot_calls$files <- c(plot_calls$files, plot_file),
    .envir = envir)
  list(out = file.path(tmp, "out"), hist = hist, fut = fut, plot_calls = plot_calls)
}

read_out <- function(path, crop = "mai") read_nc_var(path, paste0("fertl_", crop))

test_that("histsoc run writes the series and the fixed-soc slice for both methods", {
  fx <- setup_isimip4_fixture()
  main_isimip4("mai", "t-histsoc")
  for (m in c("relative", "lambda")) {
    series <- read_out(file.path(fx$out, "isimip4b", "histsoc", m,
                                 sprintf("n-fertilizer_mai_histsoc_%s_x_2018_2021.nc", m)))
    fixed <- read_out(file.path(fx$out, "isimip4b", "fixsoc", m,
                                sprintf("n-fertilizer_mai_2021soc_%s_x_2022_2024.nc", m)))
    for (k in 1:3) expect_equal(fixed[, , k], series[, , 4], tolerance = 1e-6)
  }
})

test_that("the future run uses the histsoc delayed anchor, so it continues the histsoc output", {
  fx <- setup_isimip4_fixture()
  main_isimip4("mai", "t-histsoc")
  main_isimip4("mai", "t-fut")
  hist_l <- read_out(file.path(fx$out, "isimip4b", "histsoc", "lambda",
                               "n-fertilizer_mai_histsoc_lambda_x_2018_2021.nc"))
  fut_l <- read_out(file.path(fx$out, "isimip4b", "fut", "lambda",
                              "n-fertilizer_mai_sspx_lambda_x_2022_2024.nc"))
  # Delayed-anchor cell: y* = 2021 (TS 1.5) for both runs.
  expect_equal(hist_l[2, 1, 4], 100 * 1.5 / 1.5, tolerance = 1e-6)
  expect_equal(fut_l[2, 1, 1], 100 * 1.6 / 1.5, tolerance = 1e-6)
  # Splitting the run changes nothing: one combined run gives the same values.
  combined <- scale_with_timeseries(matrix(c(120, 100), 2, 1), abind::abind(fx$hist, fx$fut, along = 3),
                                    base_year = 2020, start_year = 2018, end_year = 2024,
                                    method = "lambda", anchor_timeseries = fx$hist)
  expect_equal(fut_l, combined[, , 5:7, drop = FALSE], tolerance = 1e-6)
  expect_equal(hist_l, combined[, , 1:4, drop = FALSE], tolerance = 1e-6)
})

test_that("diagnostics and comparison PDFs are requested under isimip<root>/diagnostics", {
  fx <- setup_isimip4_fixture()
  main_isimip4("mai", "t-histsoc")
  expect_setequal(fx$plot_calls$files, c(
    file.path(fx$out, "isimip4b", "diagnostics", "relative",
              "n-fertilizer_mai_t-histsoc_relative_2018_2021_diagnostics.pdf"),
    file.path(fx$out, "isimip4b", "diagnostics", "lambda",
              "n-fertilizer_mai_t-histsoc_lambda_2018_2021_diagnostics.pdf"),
    file.path(fx$out, "isimip4b", "diagnostics",
              "comparison_relative_lambda_mai_t-histsoc.pdf")))
})

test_that("production settings run lambda only", {
  expect_identical(isimip4_scaling_methods, "lambda")
})

test_that("with lambda only, no relative outputs and no comparison PDF", {
  fx <- setup_isimip4_fixture(methods = "lambda")
  main_isimip4("mai", "t-histsoc")
  expect_true(file.exists(file.path(fx$out, "isimip4b", "histsoc", "lambda",
                                    "n-fertilizer_mai_histsoc_lambda_x_2018_2021.nc")))
  expect_false(dir.exists(file.path(fx$out, "isimip4b", "histsoc", "relative")))
  expect_equal(fx$plot_calls$files, file.path(
    fx$out, "isimip4b", "diagnostics", "lambda",
    "n-fertilizer_mai_t-histsoc_lambda_2018_2021_diagnostics.pdf"))
})

test_that("unknown crop or run is an error", {
  expect_error(main_isimip4("xyz", "4b-histsoc"), "Invalid crop name: xyz")
  expect_error(main_isimip4("mai", "nope"), "Unknown run: nope")
})

test_that("written outputs carry the contact, institution, method and fixed-soc attributes", {
  fx <- setup_isimip4_fixture()
  main_isimip4("mai", "t-histsoc")
  att <- function(path, name) {
    nc <- ncdf4::nc_open(path)
    on.exit(ncdf4::nc_close(nc))
    ncdf4::ncatt_get(nc, 0, name)$value
  }
  series <- file.path(fx$out, "isimip4b", "histsoc", "lambda", "n-fertilizer_mai_histsoc_lambda_x_2018_2021.nc")
  fixed <- file.path(fx$out, "isimip4b", "fixsoc", "lambda", "n-fertilizer_mai_2021soc_lambda_x_2022_2024.nc")
  for (f in c(series, fixed)) {
    expect_equal(att(f, "contact"), "info@pik-potsdam.de")
    expect_equal(att(f, "institution"), "Potsdam Institute for Climate Impact Research")
    expect_equal(att(f, "scaling_method"), "lambda")
  }
  has_att <- function(path, name) {
    nc <- ncdf4::nc_open(path)
    on.exit(ncdf4::nc_close(nc))
    ncdf4::ncatt_get(nc, 0, name)$hasatt
  }
  expect_false(has_att(series, "fixed_soc_year"))
  expect_identical(att(fixed, "fixed_soc_year"), 2021)
})

test_that("the comparison reads the series output files only, in order", {
  fx <- setup_isimip4_fixture()
  cap <- new.env()
  local_mocked_globals(
    compare_relative_lambda_files = function(rel_files, lambda_files, years_list, ...) {
      cap$rel <- rel_files; cap$lambda <- lambda_files; cap$years <- years_list
    })
  main_isimip4("mai", "t-histsoc")
  expect_equal(cap$rel, file.path(fx$out, "isimip4b", "histsoc", "relative",
                                  "n-fertilizer_mai_histsoc_relative_x_2018_2021.nc"))
  expect_equal(cap$lambda, file.path(fx$out, "isimip4b", "histsoc", "lambda",
                                     "n-fertilizer_mai_histsoc_lambda_x_2018_2021.nc"))
  expect_equal(cap$years, list(2018:2021))
})

test_that("a missing template is reported up front and nothing is written", {
  fx <- setup_isimip4_fixture()
  template <- file.path(isimip4_ts_roots[["4b"]], "fixsoc/n-fertilizer-5crops_2021soc_x_2022_2024.nc")
  file.remove(template)
  expect_error(main_isimip4("mai", "t-histsoc"), "main_isimip4: 1 input file\\(s\\) missing.*2021soc_x_2022_2024\\.nc")
  expect_false(dir.exists(fx$out))
})
