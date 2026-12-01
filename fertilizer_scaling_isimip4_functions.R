# ============================================================================
# Function definitions for fertilizer_scaling_isimip4.R
# ============================================================================
# Function definitions only (no side effects), like
# fertilizer_scaling_common_functions.R, which must be sourced first: these
# functions use its grid helpers, timeseries_slice(), read_timeseries_files(),
# write_fertilizer_netcdf(), scale_with_timeseries(), test_scaling(),
# plot_diagnostics() and compare_relative_lambda_files(). Reads only
# isimip4-prefixed settings and the shared ggcmi_* settings.
# ============================================================================

# ----------------------------------------------------------------------------
# aggregate_weighted_to_halfdegree
# ----------------------------------------------------------------------------
# Weighted mean of rate over each factor x factor block, weighted by weight
# (CROPGRIDS harvested area, ha; NPKGRIDS rates are per ha harvested).
# Negative or non-finite weights (ocean = -1) count as 0. A block with no
# positive weight takes the unweighted mean of its valid (finite, >= 0)
# rates instead, and is NA only when it has no valid rate; its weight stays
# 0, so applied-N mass is unchanged. Errors if a cell has positive weight but no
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
  # No harvested area in the block: unweighted mean of the valid rates.
  valid <- is.finite(rate) & rate >= 0
  n_valid <- matrix(colSums(block_columns(valid * 1, factor)), nx, ny)
  sum_valid <- matrix(colSums(block_columns(r, factor)), nx, ny)
  fallback <- !has_area & n_valid > 0
  out[fallback] <- sum_valid[fallback] / n_valid[fallback]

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

# ----------------------------------------------------------------------------
# isimip4_output_slice
# ----------------------------------------------------------------------------
# out$fixed_year NA: scaled[, , years matching out$years].
# Otherwise: scaled's out$fixed_year slice repeated length(out$years) times.
# ----------------------------------------------------------------------------
isimip4_output_slice <- function(scaled, years, out) {
  if (is.na(out$fixed_year)) {
    idx <- match(out$years, years)
    if (anyNA(idx)) stop("isimip4_output_slice: output years are not all computed")
    return(scaled[, , idx, drop = FALSE])
  }
  k <- match(out$fixed_year, years)
  if (is.na(k)) stop("isimip4_output_slice: fixed year ", out$fixed_year, " was not computed")
  array(scaled[, , k], dim = c(dim(scaled)[1:2], length(out$years)))
}

# ----------------------------------------------------------------------------
# isimip4_output_file
# ----------------------------------------------------------------------------
# <round_dir>/<template dir>/<method>/<template name with
# "n-fertilizer-5crops_<soc>_" -> "n-fertilizer_<crop>_<soc>_<method>_">
# ----------------------------------------------------------------------------
isimip4_output_file <- function(round_dir, template, crop, method) {
  name <- basename(template)
  pattern <- "^n-fertilizer-5crops_([^_]+)_"
  if (!grepl(pattern, name)) stop("isimip4_output_file: unexpected template name: ", name)
  out_name <- sub(pattern, paste0("n-fertilizer_", crop, "_\\1_", method, "_"), name)
  file.path(round_dir, dirname(template), method, out_name)
}

# ----------------------------------------------------------------------------
# write_isimip4_netcdf
# ----------------------------------------------------------------------------
# Write data [lon, lat, t] with write_fertilizer_netcdf(), copying only the
# time axis (values, units, calendar) from template_file, the ISIMIP input
# file this output mirrors. lat is neither checked nor reordered: callers pass
# it ascending with data to match, unlike the ISIMIP templates, which run
# north to south. Returns out_file invisibly. Errors if the template file is
# missing, has no time variable or time units, or has a different number of
# time steps from data.
# ----------------------------------------------------------------------------
write_isimip4_netcdf <- function(data, lon, lat, template_file, out_file, crop, global_atts) {
  if (!file.exists(template_file)) stop("Template file does not exist: ", template_file)
  tnc <- nc_open(template_file)
  on.exit(nc_close(tnc), add = TRUE)
  if (!("time" %in% c(names(tnc$dim), names(tnc$var)))) {
    stop("write_isimip4_netcdf: template has no time variable: ", template_file)
  }
  time_vals <- as.vector(ncvar_get(tnc, "time"))
  time_units <- ncatt_get(tnc, "time", "units")
  if (!time_units$hasatt) {
    stop("write_isimip4_netcdf: template time has no units attribute: ", template_file)
  }
  cal <- ncatt_get(tnc, "time", "calendar")
  if (length(time_vals) != dim(data)[3]) {
    stop("write_isimip4_netcdf: template has ", length(time_vals),
         " time steps but data has ", dim(data)[3])
  }
  dim_time <- ncdim_def("time", time_units$value, time_vals,
                        calendar = if (cal$hasatt) cal$value else NA)
  write_fertilizer_netcdf(data, lon, lat, dim_time, out_file, crop, global_atts)
}

# ----------------------------------------------------------------------------
# isimip4_input_files
# ----------------------------------------------------------------------------
# Every input file a run of main_isimip4 reads for the given crop (a
# ggcmi_cropnames code) and runs (a subset of isimip4_runs): the crop's
# NPKGRIDS and CROPGRIDS files, the anchor file every run reads, and each run's
# time-series and template files. Paths are relative to the working directory
# when the settings' paths are.
# ----------------------------------------------------------------------------
isimip4_input_files <- function(crop, runs) {
  npk_name <- ggcmi_crop_to_inputcrop[[crop]]
  c(file.path(isimip4_npkgrids_path, sprintf(isimip4_npkgrids_file_pattern, npk_name)),
    file.path(isimip4_cropgrids_path, sprintf(isimip4_cropgrids_file_pattern, npk_name)),
    file.path(isimip4_ts_roots[[isimip4_anchor$root]], isimip4_anchor$file),
    unlist(lapply(runs, function(run) {
      file.path(isimip4_ts_roots[[run$root]], c(vapply(run$inputs, function(x) x$file, ""),
                                                vapply(run$outputs, function(x) x$template, "")))
    })))
}

# ----------------------------------------------------------------------------
# main_isimip4
# ----------------------------------------------------------------------------
# Process one crop for one run in isimip4_runs: build the NPKGRIDS base map,
# read the run's time series, scale with each method in
# isimip4_scaling_methods using one set of per-cell parameters (TS(base
# year) and the delayed-anchor search series from isimip4_anchor), write
# each output in the run's outputs list, and write diagnostics PDFs under
# <output>/isimip<root>/diagnostics/<method>/ (<root> is the run's root, "4a"
# or "4b"). When both methods run, also write the relative-vs-lambda
# comparison PDF, diagnostics/comparison_relative_lambda_<crop>_<run>.pdf.
# Any missing input is an error, reported for all missing files at once before
# anything is computed (see isimip4_input_files).
# Returns (invisibly) list(<method> = scaled [lon, lat, t]).
# ----------------------------------------------------------------------------
main_isimip4 <- function(crop, run_name) {
  if (!(crop %in% ggcmi_cropnames)) stop("Invalid crop name: ", crop)
  run <- isimip4_runs[[run_name]]
  if (is.null(run)) {
    stop("Unknown run: ", run_name, " - must be one of: ",
         paste(names(isimip4_runs), collapse = ", "))
  }
  needed <- unique(isimip4_input_files(crop, isimip4_runs[run_name]))
  missing <- needed[!file.exists(needed)]
  if (length(missing) > 0) {
    stop("main_isimip4: ", length(missing), " input file(s) missing:\n  ",
         paste(missing, collapse = "\n  "))
  }
  print(paste("Processing crop:", crop, "run:", run_name))
  funcgroup <- isimip4_crop_to_funcgroup[[crop]]
  npk_name <- ggcmi_crop_to_inputcrop[[crop]]

  base <- load_npkgrids_base_rate(
    file.path(isimip4_npkgrids_path, sprintf(isimip4_npkgrids_file_pattern, npk_name)),
    file.path(isimip4_cropgrids_path, sprintf(isimip4_cropgrids_file_pattern, npk_name)))

  anchor <- read_timeseries_files(
    file.path(isimip4_ts_roots[[isimip4_anchor$root]], isimip4_anchor$file),
    list(isimip4_anchor$years), funcgroup)
  base_idx <- match(isimip4_base_year, anchor$years)
  if (is.na(base_idx)) stop("Base year ", isimip4_base_year, " is not in the anchor series")
  base_ts <- timeseries_slice(anchor$data, base_idx)

  ts_root <- isimip4_ts_roots[[run$root]]
  ts <- read_timeseries_files(
    file.path(ts_root, vapply(run$inputs, function(x) x$file, "")),
    lapply(run$inputs, function(x) x$years), funcgroup)
  for (g in list(anchor, ts)) {
    if (!isTRUE(all.equal(g$lon, base$lon)) || !isTRUE(all.equal(g$lat, base$lat))) {
      stop("main_isimip4: time-series grid differs from the base-map grid")
    }
  }
  start_year <- ts$years[1]
  end_year <- ts$years[length(ts$years)]

  round_dir <- file.path(isimip4_output_base_path, paste0("isimip", run$root))
  diag_dir <- file.path(round_dir, "diagnostics")
  scaled_by_method <- list()
  for (method in isimip4_scaling_methods) {
    scaled <- scale_with_timeseries(base$data, ts$data, isimip4_base_year,
                                    start_year, end_year, method = method,
                                    base_timeseries = base_ts,
                                    anchor_timeseries = anchor$data)
    test_scaling(scaled, ts$data, base$data, start_year, isimip4_base_year, method = method)
    method_diag_dir <- file.path(diag_dir, method)
    dir.create(method_diag_dir, recursive = TRUE, showWarnings = FALSE)
    plot_diagnostics(base$data, scaled, ts$data, base$lon, base$lat,
                     start_year, end_year, crop, run_name, method_diag_dir,
                     method = method, base_timeseries_override = base_ts,
                     plot_file = file.path(method_diag_dir, sprintf(
                       "n-fertilizer_%s_%s_%s_%d_%d_diagnostics.pdf",
                       crop, run_name, method, start_year, end_year)),
                     ref_year = isimip4_base_year)
    for (out in run$outputs) {
      out_file <- isimip4_output_file(round_dir, out$template, crop, method)
      print(paste("Writing output to", out_file))
      # fixed_soc_year (a number) is present only in fixed-soc outputs.
      fixed_att <- if (is.na(out$fixed_year)) list() else list(fixed_soc_year = out$fixed_year)
      write_isimip4_netcdf(
        isimip4_output_slice(scaled, ts$years, out),
        base$lon, base$lat,
        file.path(ts_root, out$template),
        out_file,
        crop,
        c(list(source = paste0("NPKGRIDS v1.08 N application rates (Nguyen et al. 2024), ",
                             "aggregated to 0.5 degrees weighted by CROPGRIDS v1.08 harvested area, ",
                             "scaled by ISIMIP", run$root, " ", funcgroup, " time series"),
             base_year = isimip4_base_year,
             scaling_method = method,
             isimip_run = run_name),
          fixed_att,
          list(creation_date = as.character(Sys.Date()),
               contact = "info@pik-potsdam.de",
               institution = "Potsdam Institute for Climate Impact Research")))
    }
    scaled_by_method[[method]] <- scaled
  }
  if (all(c("relative", "lambda") %in% names(scaled_by_method))) {
    # Compare the outputs as written, as ISIMIP3b does: the run's series
    # files (fixed-soc outputs are slices of them), in order.
    series <- Filter(function(out) is.na(out$fixed_year), run$outputs)
    series_files <- function(method) {
      vapply(series, function(out) isimip4_output_file(round_dir, out$template, crop, method), "")
    }
    compare_relative_lambda_files(
      series_files("relative"), series_files("lambda"),
      lapply(series, function(out) out$years), paste0("fertl_", crop), crop,
      plot_file = file.path(diag_dir, sprintf("comparison_relative_lambda_%s_%s.pdf",
                                              crop, run_name)),
      ref_year = isimip4_base_year)
  }
  print(paste("Completed processing for", crop, run_name))
  invisible(scaled_by_method)
}
