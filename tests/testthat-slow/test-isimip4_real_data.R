# Real-data checks for the ISIMIP4 pipeline. Skipped when the
# NPKGRIDS or CROPGRIDS inputs aren't available (see DEVELOPMENT.md).

test_that("maize base map conserves NPKGRIDS applied N mass and has the ISIMIP grid", {
  # The settings' input paths default to ./data/..., relative to the repo root.
  withr::local_dir(testthat::test_path("..", ".."))
  npk_maize <- file.path(isimip4_npkgrids_path, sprintf(isimip4_npkgrids_file_pattern, "maize"))
  cg_maize  <- file.path(isimip4_cropgrids_path, sprintf(isimip4_cropgrids_file_pattern, "maize"))
  skip_if_not(file.exists(npk_maize) && file.exists(cg_maize), "NPKGRIDS/CROPGRIDS not available")
  base <- load_npkgrids_base_rate(npk_maize, cg_maize)
  expect_equal(dim(base$data), c(720L, 360L))
  expect_equal(base$lon, seq(-179.75, 179.75, by = 0.5))
  expect_equal(base$lat, seq(-89.75, 89.75, by = 0.5))

  nc <- ncdf4::nc_open(npk_maize); rate <- ncdf4::ncvar_get(nc, "Nrate"); ncdf4::nc_close(nc)
  nc <- ncdf4::nc_open(cg_maize); area <- ncdf4::ncvar_get(nc, "harvarea"); ncdf4::nc_close(nc)
  fine_mass <- sum((rate * area)[rate > 0 & area > 0])
  coarse_mass <- sum(base$data * base$weight, na.rm = TRUE)
  expect_equal(coarse_mass, fine_mass, tolerance = 1e-9)
})
