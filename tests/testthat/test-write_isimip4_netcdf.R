# Tests for write_isimip4_netcdf() in fertilizer_scaling_isimip4_functions.R

test_that("time axis is copied from the template, data and attributes written", {
  tmp <- withr::local_tempdir()
  lon <- c(0.25, 0.75); lat <- c(0.25)
  tmpl <- make_ts_nc(file.path(tmp, "tmpl.nc"), "c4ann_fertl", lon, lat, 2, 2022,
                     time_units = "days since 1850-1-1 00:00:00",
                     time_vals = c(62415, 62780), calendar = "365_day")

  out <- file.path(tmp, "sub", "out.nc")
  data <- array(c(1, NA, 3, 4), dim = c(2, 1, 2))
  expect_equal(write_isimip4_netcdf(data, lon, lat, tmpl, out, "mai",
                                    list(scaling_method = "lambda", base_year = 2020L)),
               out)
  nc <- ncdf4::nc_open(out)
  on.exit(ncdf4::nc_close(nc))
  expect_equal(as.vector(ncdf4::ncvar_get(nc, "time")), c(62415, 62780))
  expect_equal(ncdf4::ncatt_get(nc, "time", "calendar")$value, "365_day")
  expect_equal(ncdf4::ncatt_get(nc, "time", "units")$value, "days since 1850-1-1 00:00:00")
  expect_equal(as.vector(ncdf4::ncvar_get(nc, "fertl_mai")), c(1, NA, 3, 4))
  expect_equal(ncdf4::ncatt_get(nc, 0, "scaling_method")$value, "lambda")
})

test_that("a template with a different number of time steps is an error", {
  tmp <- withr::local_tempdir()
  tmpl <- make_ts_nc(file.path(tmp, "t.nc"), "c4ann_fertl", c(0.25, 0.75), 0.25, 3, 2018)
  expect_error(write_isimip4_netcdf(array(1, c(2, 1, 2)), c(0.25, 0.75), 0.25, tmpl,
                                    file.path(tmp, "o.nc"), "mai", list()),
               "template has 3 time steps but data has 2")
})

test_that("a template without a calendar gives an output without one, with units and values copied", {
  tmp <- withr::local_tempdir()
  tmpl <- make_ts_nc(file.path(tmp, "t.nc"), "c4ann_fertl", c(0.25, 0.75), 0.25, 2, 2018)
  out <- file.path(tmp, "o.nc")
  write_isimip4_netcdf(array(1, c(2, 1, 2)), c(0.25, 0.75), 0.25, tmpl, out, "mai", list())
  nc <- ncdf4::nc_open(out)
  on.exit(ncdf4::nc_close(nc))
  expect_false(ncdf4::ncatt_get(nc, "time", "calendar")$hasatt)
  expect_equal(ncdf4::ncatt_get(nc, "time", "units")$value, "years since 2017 -1-1 00:00:00")
  expect_equal(as.vector(ncdf4::ncvar_get(nc, "time")), c(1, 2))
})

test_that("a template without a time variable is an error", {
  tmp <- withr::local_tempdir()
  tmpl <- make_grids_nc(file.path(tmp, "t.nc"), c(0.25, 0.75), 0.25,
                        list(v = matrix(1, 2, 1)))
  expect_error(write_isimip4_netcdf(array(1, c(2, 1, 2)), c(0.25, 0.75), 0.25, tmpl,
                                    file.path(tmp, "o.nc"), "mai", list()),
               "write_isimip4_netcdf: template has no time variable")
})

test_that("a template whose time variable has no units attribute is an error", {
  tmp <- withr::local_tempdir()
  tmpl <- file.path(tmp, "t.nc")
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", c(0.25, 0.75))
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", 0.25)
  dim_time <- ncdf4::ncdim_def("time", "", 1:2)
  nc <- ncdf4::nc_create(tmpl, ncdf4::ncvar_def("v", "kg ha-1 yr-1", list(dim_lon, dim_lat, dim_time)))
  ncdf4::nc_close(nc)
  nc <- ncdf4::nc_open(tmpl)
  has_units <- ncdf4::ncatt_get(nc, "time", "units")$hasatt
  ncdf4::nc_close(nc)
  expect_false(has_units)
  expect_error(write_isimip4_netcdf(array(1, c(2, 1, 2)), c(0.25, 0.75), 0.25, tmpl,
                                    file.path(tmp, "o.nc"), "mai", list()),
               "write_isimip4_netcdf: template time has no units attribute")
})
