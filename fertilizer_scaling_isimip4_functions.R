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
# load_gapfilled_base_rate
# ----------------------------------------------------------------------------
# The [lon, lat] base map for one crop, read from the crop's gap-filled
# 0.5 degree product file (NPKGRIDS gap-fill pipeline output:
# NPKGRIDS_0p5deg_gapfilled_<input_crop>.nc, variables Nrate and harvarea).
# ncdf4 maps the file's missval to NA; a rate that is NA or <= 0 means
# "no rate" and stays NA in data (the lambda path gives those cells the raw
# time series, as it did for cells the aggregation left NA). Non-finite or
# negative harvarea becomes 0. lon must be strictly ascending; a descending
# lat is flipped to ascending (shared lat_to_ascending), with harvarea
# flipped to match. Errors if the file is missing or if its
# Nrate/harvarea/lon/lat dimensions disagree.
#
# Returns list(data, lon, lat, weight), the shape main_isimip4() uses:
# data is the 0.5 degree rate [kg N/ha harvested], weight the file's
# harvarea [ha] beside each cell.
# ----------------------------------------------------------------------------
load_gapfilled_base_rate <- function(file) {
  if (!file.exists(file)) stop("Input file does not exist: ", file)
  nc <- nc_open(file)
  on.exit(nc_close(nc), add = TRUE)
  lon <- as.vector(ncvar_get(nc, "lon"))
  lat <- as.vector(ncvar_get(nc, "lat"))
  stop_unless_ascending(lon, "load_gapfilled_base_rate: lon")
  rate <- ncvar_get(nc, "Nrate", collapse_degen = FALSE)
  area <- ncvar_get(nc, "harvarea", collapse_degen = FALSE)
  if (length(dim(rate)) != 2 || !identical(dim(rate), dim(area)) ||
      !identical(dim(rate), c(length(lon), length(lat)))) {
    stop("load_gapfilled_base_rate: Nrate/harvarea/lon/lat dims disagree in ", file)
  }
  rate[!is.finite(rate) | rate <= 0] <- NA
  area[!is.finite(area) | area < 0] <- 0
  flipped <- any(diff(lat) < 0)
  asc <- lat_to_ascending(rate, lat, "load_gapfilled_base_rate")
  weight <- if (flipped) area[, rev(seq_len(ncol(area))), drop = FALSE] else area
  list(data = asc$data, lon = lon, lat = asc$lat, weight = weight)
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
# <round_dir>/<template dir>[/<method>]/<template name with
# "n-fertilizer-5crops_<soc>_" -> "n-fertilizer_<crop>_<soc>_[<method>_]">.
# The method appears only when isimip4_scaling_methods has more than one
# entry: with several methods the <method> directory and name tag keep their
# files apart (the relative-vs-lambda comparison reads them back by path);
# with the single production method (lambda) it distinguishes nothing, so
# neither the directory nor the name carries it.
# ----------------------------------------------------------------------------
isimip4_output_file <- function(round_dir, template, crop, method) {
  name <- basename(template)
  pattern <- "^n-fertilizer-5crops_([^_]+)_"
  if (!grepl(pattern, name)) stop("isimip4_output_file: unexpected template name: ", name)
  multi <- length(isimip4_scaling_methods) > 1
  out_name <- sub(pattern,
                  paste0("n-fertilizer_", crop, "_\\1_", if (multi) paste0(method, "_") else ""),
                  name)
  if (multi) file.path(round_dir, dirname(template), method, out_name) else
    file.path(round_dir, dirname(template), out_name)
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
# gap-filled 0.5 degree base-rate file, the anchor file every run reads, and
# each run's time-series and template files. Paths are relative to the working
# directory when the settings' paths are.
# ----------------------------------------------------------------------------
isimip4_input_files <- function(crop, runs) {
  npk_name <- ggcmi_crop_to_inputcrop[[crop]]
  c(file.path(isimip4_gapfilled_path, sprintf(isimip4_gapfilled_file_pattern, npk_name)),
    file.path(isimip4_ts_roots[[isimip4_anchor$root]], isimip4_anchor$file),
    unlist(lapply(runs, function(run) {
      file.path(isimip4_ts_roots[[run$root]], c(vapply(run$inputs, function(x) x$file, ""),
                                                vapply(run$outputs, function(x) x$template, "")))
    })))
}

# ----------------------------------------------------------------------------
# main_isimip4
# ----------------------------------------------------------------------------
# Process one crop for one run in isimip4_runs: load the crop's gap-filled
# base map,
# read the run's time series, scale with each method in
# isimip4_scaling_methods using one set of per-cell parameters (TS(base
# year) and the delayed-anchor search series from isimip4_anchor), write
# each output in the run's outputs list, and write diagnostics PDFs under
# <output>/isimip<root>/diagnostics/ (<root> is the run's root, "4a" or "4b";
# with more than one scaling method, each method's PDFs go into a <method>/
# subdirectory and PDF and output names carry the method). When both methods
# run, also write the relative-vs-lambda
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

  base <- load_gapfilled_base_rate(
    file.path(isimip4_gapfilled_path, sprintf(isimip4_gapfilled_file_pattern, npk_name)))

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
  multi_method <- length(isimip4_scaling_methods) > 1
  scaled_by_method <- list()
  for (method in isimip4_scaling_methods) {
    scaled <- scale_with_timeseries(base$data, ts$data, isimip4_base_year,
                                    start_year, end_year, method = method,
                                    base_timeseries = base_ts,
                                    anchor_timeseries = anchor$data)
    test_scaling(scaled, ts$data, base$data, start_year, isimip4_base_year, method = method)
    method_diag_dir <- if (multi_method) file.path(diag_dir, method) else diag_dir
    dir.create(method_diag_dir, recursive = TRUE, showWarnings = FALSE)
    plot_diagnostics(base$data, scaled, ts$data, base$lon, base$lat,
                     start_year, end_year, crop, run_name, method_diag_dir,
                     method = method, base_timeseries_override = base_ts,
                     plot_file = file.path(method_diag_dir, sprintf(
                       "n-fertilizer_%s_%s_%s%d_%d_diagnostics.pdf",
                       crop, run_name, if (multi_method) paste0(method, "_") else "",
                       start_year, end_year)),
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
                             "gap-filled to 0.5 degrees, scaled by ISIMIP", run$root,
                             " ", funcgroup, " time series"),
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
