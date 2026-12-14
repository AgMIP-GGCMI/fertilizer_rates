# Tests for isimip4_output_slice() and isimip4_output_file() in fertilizer_scaling_isimip4_functions.R

scaled <- array(seq_len(2 * 1 * 4), dim = c(2, 1, 4))   # years 2018:2021
years <- 2018:2021

test_that("a series output takes the matching years", {
  out <- list(years = 2020:2021, fixed_year = NA)
  expect_equal(isimip4_output_slice(scaled, years, out), scaled[, , 3:4, drop = FALSE])
})

test_that("a fixed-soc output repeats one year's slice over its years", {
  out <- list(years = 2022:2024, fixed_year = 2019)
  s <- isimip4_output_slice(scaled, years, out)
  expect_equal(dim(s), c(2L, 1L, 3L))
  for (k in 1:3) expect_equal(s[, , k], scaled[, , 2])
})

test_that("years outside the computed series are errors", {
  expect_error(isimip4_output_slice(scaled, years, list(years = 2021:2022, fixed_year = NA)),
               "not all computed")
  expect_error(isimip4_output_slice(scaled, years, list(years = 2030, fixed_year = 2017)),
               "fixed year 2017 was not computed")
})

test_that("output file names mirror the ISIMIP template", {
  template <- "ssp1vlsoc-noadapt/n-fertilizer-5crops_ssp1vl_30arcmin_annual_2022_2100.nc"
  # Single production method: neither the directory nor the name carries it.
  local_mocked_globals(isimip4_scaling_methods = "lambda")
  expect_equal(
    isimip4_output_file("/o/isimip4b", template, "mai", "lambda"),
    "/o/isimip4b/ssp1vlsoc-noadapt/n-fertilizer_mai_ssp1vl_30arcmin_annual_2022_2100.nc")
  # Several methods: the <method> directory and name tag keep the files apart.
  local_mocked_globals(isimip4_scaling_methods = c("relative", "lambda"))
  expect_equal(
    isimip4_output_file("/o/isimip4b", template, "mai", "lambda"),
    "/o/isimip4b/ssp1vlsoc-noadapt/lambda/n-fertilizer_mai_ssp1vl_lambda_30arcmin_annual_2022_2100.nc")
  expect_error(isimip4_output_file("/o", "x/other.nc", "mai", "lambda"), "unexpected template name")
})
