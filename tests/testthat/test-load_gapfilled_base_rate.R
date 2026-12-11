# Tests for load_gapfilled_base_rate() in fertilizer_scaling_isimip4_functions.R

test_that("load_gapfilled_base_rate reads Nrate and harvarea on the file's grid", {
  tmp <- withr::local_tempdir()
  lon <- c(0.25, 0.75); lat <- c(0.25, 0.75)
  f <- make_grids_nc(file.path(tmp, "gf.nc"), lon, lat,
                     list(Nrate = matrix(c(100, 0, 1e20, 300), 2, 2),
                          harvarea = matrix(c(10, 5, 0, -1), 2, 2)),
                     missval = 1e20)
  out <- load_gapfilled_base_rate(f)
  # The missval cell (read as NA by ncdf4) and the non-positive rate become
  # NA; the negative harvarea becomes 0.
  expect_equal(out$data, matrix(c(100, NA, NA, 300), 2, 2))
  expect_equal(out$lon, lon)
  expect_equal(out$lat, lat)
  expect_equal(out$weight, matrix(c(10, 5, 0, 0), 2, 2))
})

test_that("a descending lat is flipped to ascending, data and weight with it", {
  tmp <- withr::local_tempdir()
  lon <- c(0.25, 0.75); lat <- c(0.75, 0.25)
  f <- make_grids_nc(file.path(tmp, "gf.nc"), lon, lat,
                     list(Nrate = matrix(c(100, 200, 300, 400), 2, 2),
                          harvarea = matrix(c(1, 2, 3, 4), 2, 2)))
  out <- load_gapfilled_base_rate(f)
  # Flipping reverses the lat columns: the old second column (lat 0.25) leads.
  expect_equal(out$lat, c(0.25, 0.75))
  expect_equal(out$data, matrix(c(300, 400, 100, 200), 2, 2))
  expect_equal(out$weight, matrix(c(3, 4, 1, 2), 2, 2))
})

test_that("a missing file and a descending lon are errors", {
  expect_error(load_gapfilled_base_rate("nope.nc"), "Input file does not exist")
  tmp <- withr::local_tempdir()
  f <- make_grids_nc(file.path(tmp, "lon-desc.nc"), c(0.75, 0.25), c(0.25, 0.75),
                     list(Nrate = matrix(1, 2, 2), harvarea = matrix(1, 2, 2)))
  expect_error(load_gapfilled_base_rate(f), "lon is not strictly ascending")
})
