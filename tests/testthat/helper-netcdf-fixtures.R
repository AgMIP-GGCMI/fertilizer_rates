# tests/testthat/helper-netcdf-fixtures.R
#
# Builders for tiny synthetic NetCDFs used by the coverage tests, and a reader
# (read_nc_var) for checking written ones.
#
# The 5-min spatial NetCDFs and the time-series NetCDFs follow the
# variable/dim schema that main_isimip3b() in
# fertilizer_scaling_isimip3b_functions.R reads: 5-min files have a "<input_crop>Napprate" variable with
# "longitude"/"latitude" dims (and optionally a time dim), while TS
# files have a "<funcgroup>" variable (e.g. "fertl_c4ann") with
# "lon"/"lat"/"time" dims.

# Write one or more variables on a [lon, lat] grid, with an optional time
# dimension. vars: named list of arrays. Used for NPKGRIDS/CROPGRIDS-style
# files (2-D, "lon"/"lat") and, through make_5min_spatial_nc(), for the
# Mueller et al. 5-arcmin files ("longitude"/"latitude", optional time).
make_grids_nc <- function(path, lon, lat, vars, dim_names = c("lon", "lat"),
                          units = "-", missval = NULL, time = NULL) {
  dims <- list(ncdf4::ncdim_def(dim_names[1], "degrees_east", lon),
               ncdf4::ncdim_def(dim_names[2], "degrees_north", lat))
  if (!is.null(time)) dims[[3]] <- ncdf4::ncdim_def("time", "years", time)
  ncvs <- lapply(names(vars), function(nm)
    ncdf4::ncvar_def(nm, units, dims, missval = missval, prec = "float"))
  nc <- ncdf4::nc_create(path, ncvs)
  for (k in seq_along(ncvs)) ncdf4::ncvar_put(nc, ncvs[[k]], vars[[k]])
  ncdf4::nc_close(nc)
  invisible(path)
}

make_5min_spatial_nc <- function(path, input_crop, lon, lat,
                                 data = NULL, time = NULL) {
  if (is.null(data)) {
    data <- if (is.null(time)) {
      matrix(100, nrow = length(lon), ncol = length(lat))
    } else {
      array(100, dim = c(length(lon), length(lat), length(time)))
    }
  }
  make_grids_nc(path, lon, lat,
                setNames(list(data), paste0(input_crop, "Napprate")),
                dim_names = c("longitude", "latitude"),
                units = "kg ha-1 yr-1", missval = 1e20, time = time)
}

# By default the time axis is "years since <start_year - 1>-1-1" with values
# 1..nyears. Pass time_units and time_vals (length nyears) to write an explicit
# axis instead, with an optional calendar attribute (e.g. "365_day").
# time_units requires time_vals of length nyears; time_vals and calendar are an
# error without time_units.
make_ts_nc <- function(path, var_name, lon, lat, nyears,
                       start_year, data = NULL, missval = 1e20,
                       time_units = NULL, time_vals = NULL, calendar = NA) {
  nlon <- length(lon); nlat <- length(lat)
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  if (is.null(time_units)) {
    if (!is.null(time_vals) || !is.na(calendar)) {
      stop("make_ts_nc: time_vals and calendar require time_units")
    }
    dim_time <- ncdf4::ncdim_def(
      "time",
      paste("years since", start_year - 1, "-1-1 00:00:00"),
      seq_len(nyears)
    )
  } else {
    if (is.null(time_vals)) stop("make_ts_nc: time_units given without time_vals")
    if (length(time_vals) != nyears) {
      stop("make_ts_nc: time_vals has length ", length(time_vals), " but nyears is ", nyears)
    }
    dim_time <- ncdf4::ncdim_def("time", time_units, time_vals, calendar = calendar)
  }
  if (is.null(data)) data <- array(50, dim = c(nlon, nlat, nyears))
  ncv <- ncdf4::ncvar_def(var_name, "kg ha-1 yr-1",
                          dim = list(dim_lon, dim_lat, dim_time),
                          missval = missval, prec = "float")
  nc <- ncdf4::nc_create(path, list(ncv))
  ncdf4::ncvar_put(nc, ncv, data)
  ncdf4::nc_close(nc)
  invisible(path)
}

# Build a per-test root layout for output_base_path / base_path_timeseries
# overrides. Returns a list of the paths so tests can address subdirs by name.
make_layout_dirs <- function(root) {
  dir.create(file.path(root, "histsoc", "relative"), recursive = TRUE,
             showWarnings = FALSE)
  dir.create(file.path(root, "histsoc", "lambda"), recursive = TRUE,
             showWarnings = FALSE)
  invisible(root)
}

# Read one variable from a NetCDF file with its degenerate dims kept, so a
# 2 x 1 grid comes back as a [2, 1, t] array.
read_nc_var <- function(path, var_name) {
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  ncdf4::ncvar_get(nc, var_name, collapse_degen = FALSE)
}
