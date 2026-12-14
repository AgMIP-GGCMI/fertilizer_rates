# tests/testthat/test-plot_map.R
#
# plot_map() must survive constant map pages. The ISIMIP4 lambda floor zeroes
# a pre-industrial slice entirely; with a collapsed zlim, fields' image.plot
# legend feeds an all-equal breaks vector to image() and aborts with
# "increasing 'x' and 'y' values expected" unless plot_map widens the range.

test_that("plot_map renders constant maps without a legend crash", {
  withr::local_pdf(file.path(withr::local_tempdir(), "constant.pdf"))
  lon <- seq(0, 3.5, by = 0.5)
  lat <- seq(-10, -5.5, by = 0.5)
  expect_error(plot_map(lon, lat, matrix(0, length(lon), length(lat)),
                        "all zero", add_markers = FALSE), NA)
  expect_error(plot_map(lon, lat, matrix(0, length(lon), length(lat)),
                        "all zero diverging", diverging = TRUE,
                        add_markers = FALSE), NA)
  expect_error(plot_map(lon, lat, matrix(NA_real_, length(lon), length(lat)),
                        "all NA", add_markers = FALSE), NA)
})
