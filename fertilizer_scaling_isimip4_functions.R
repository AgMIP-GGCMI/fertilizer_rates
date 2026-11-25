# ============================================================================
# Function definitions for fertilizer_scaling_isimip4.R
# ============================================================================
# Function definitions only (no side effects), like
# fertilizer_scaling_functions.R, which must be sourced first: these
# functions use its grid helpers, read_timeseries_nc(),
# write_fertilizer_netcdf(), scale_with_timeseries(), test_scaling(),
# plot_diagnostics() and plot_relative_lambda_comparison(). Reads only
# isimip4-prefixed settings and the shared ggcmi_* settings.
# ============================================================================

# ----------------------------------------------------------------------------
# aggregate_weighted_to_halfdegree
# ----------------------------------------------------------------------------
# Weighted mean of rate over each factor x factor block, weighted by weight
# (CROPGRIDS harvested area, ha; NPKGRIDS rates are per ha harvested).
# Negative or non-finite weights (ocean = -1) count as 0. Blocks with no
# positive weight are NA. Errors if a cell has positive weight but no
# valid (finite, >= 0) rate, if the input is wrongly shaped (not 2-D,
# rate/weight dims differ, dims not a multiple of factor, lon/lat lengths
# not matching the dims), or if lon is not already ascending.
#
# Returns list(data, lon, lat, weight): data and weight are
# [nx/factor, ny/factor]; weight is the block's total weight. lat is
# returned ascending (data flipped to match).
# ----------------------------------------------------------------------------
aggregate_weighted_to_halfdegree <- function(rate, weight, lon, lat, factor = 10) {
  # The block reshape would silently scramble or recycle wrongly shaped input.
  if (length(dim(rate)) != 2 || !identical(dim(rate), dim(weight))) {
    stop("aggregate_weighted_to_halfdegree: rate and weight must be 2-D [lon, lat] with the same dims")
  }
  if (dim(rate)[1] %% factor != 0 || dim(rate)[2] %% factor != 0) {
    stop("aggregate_weighted_to_halfdegree: dims are not multiples of factor")
  }
  if (length(lon) != dim(rate)[1] || length(lat) != dim(rate)[2]) {
    stop("aggregate_weighted_to_halfdegree: lon/lat lengths don't match the rate dims")
  }
  w <- weight
  w[!is.finite(w) | w < 0] <- 0
  bad <- w > 0 & !(is.finite(rate) & rate >= 0)
  if (any(bad)) {
    stop("aggregate_weighted_to_halfdegree: ", sum(bad),
         " cells have positive weight but no valid rate")
  }
  r <- rate
  r[!is.finite(r) | r < 0] <- 0
  nx <- dim(rate)[1] %/% factor
  ny <- dim(rate)[2] %/% factor
  num <- matrix(colSums(block_columns(r * w, factor)), nx, ny)
  den <- matrix(colSums(block_columns(w, factor)), nx, ny)
  out <- matrix(NA_real_, nx, ny)
  has_area <- den > 0
  out[has_area] <- num[has_area] / den[has_area]

  lon_out <- stop_unless_ascending(block_centres(lon, factor),
                                   "aggregate_weighted_to_halfdegree: lon")
  lat_out <- block_centres(lat, factor)
  out_asc <- lat_to_ascending(out, lat_out, "aggregate_weighted_to_halfdegree")
  den_asc <- lat_to_ascending(den, lat_out, "aggregate_weighted_to_halfdegree")
  list(data = out_asc$data, lon = lon_out, lat = out_asc$lat, weight = den_asc$data)
}

# ----------------------------------------------------------------------------
# load_npkgrids_base_rate
# ----------------------------------------------------------------------------
# Read NPKGRIDS Nrate and CROPGRIDS harvarea for one crop and aggregate to
# the coarse grid with aggregate_weighted_to_halfdegree(). Errors if either
# input file is missing or if the NPKGRIDS and CROPGRIDS grids differ.
# ----------------------------------------------------------------------------
load_npkgrids_base_rate <- function(npk_file, cg_file, factor = 10) {
  for (f in c(npk_file, cg_file)) {
    if (!file.exists(f)) stop("Input file does not exist: ", f)
  }
  nc_n <- nc_open(npk_file)
  on.exit(nc_close(nc_n), add = TRUE)
  nc_c <- nc_open(cg_file)
  on.exit(nc_close(nc_c), add = TRUE)
  lon <- as.vector(ncvar_get(nc_n, "lon"))
  lat <- as.vector(ncvar_get(nc_n, "lat"))
  if (!isTRUE(all.equal(lon, as.vector(ncvar_get(nc_c, "lon")))) ||
      !isTRUE(all.equal(lat, as.vector(ncvar_get(nc_c, "lat"))))) {
    stop("load_npkgrids_base_rate: NPKGRIDS and CROPGRIDS grids differ")
  }
  rate <- ncvar_get(nc_n, "Nrate", collapse_degen = FALSE)
  area <- ncvar_get(nc_c, "harvarea", collapse_degen = FALSE)
  aggregate_weighted_to_halfdegree(rate, area, lon, lat, factor)
}
