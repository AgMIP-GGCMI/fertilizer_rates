# Tests for load_npkgrids_base_rate() in fertilizer_scaling_isimip4_functions.R

test_that("load_npkgrids_base_rate reads Nrate and harvarea and aggregates", {
  tmp <- withr::local_tempdir()
  lon <- c(0.125, 0.375, 0.625, 0.875); lat <- c(0.125, 0.375)
  npk <- make_grids_nc(file.path(tmp, "npk.nc"), lon, lat,
                       list(Nrate = matrix(c(100, 200, 0, 50, 300, 0, 0, 0), 4)))
  cg <- make_grids_nc(file.path(tmp, "cg.nc"), lon, lat,
                      list(harvarea = matrix(c(1, 3, 0, 2, 1, 0, 0, 0), 4)))
  out <- load_npkgrids_base_rate(npk, cg, factor = 2)
  expect_equal(out$data[, 1], c(200, 50))
  expect_equal(out$lon, c(0.25, 0.75))
  expect_equal(out$lat, 0.25)
  expect_equal(out$weight, matrix(c(5, 2), 2, 1))
})

test_that("a missing NPKGRIDS or CROPGRIDS file is an error", {
  expect_error(load_npkgrids_base_rate("nope.nc", "nope2.nc"), "Input file does not exist")
})

test_that("mismatched grids are an error", {
  tmp <- withr::local_tempdir()
  npk <- make_grids_nc(file.path(tmp, "npk.nc"), c(0.125, 0.375), c(0.125, 0.375),
                       list(Nrate = matrix(1, 2, 2)))
  cg <- make_grids_nc(file.path(tmp, "cg.nc"), c(1.125, 1.375), c(0.125, 0.375),
                      list(harvarea = matrix(1, 2, 2)))
  expect_error(load_npkgrids_base_rate(npk, cg, factor = 2), "grids differ")
})
