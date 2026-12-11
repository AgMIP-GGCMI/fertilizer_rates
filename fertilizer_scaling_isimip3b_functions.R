# ============================================================================
# Function definitions for fertilizer_scaling_isimip3b.R
# ============================================================================
# Function definitions only (no side effects), like
# fertilizer_scaling_isimip4_functions.R, for the ISIMIP3b round: main_isimip3b() and
# the three functions only it uses (compare_relative_lambda(),
# aggregate_to_halfdegree() and read_timeseries_year_slice()). Needs
# fertilizer_scaling_common_functions.R (the shared helpers) and
# fertilizer_scaling_isimip3b_settings.R (the settings globals they read)
# sourced first.
# ============================================================================

# ============================================================================
# FUNCTION: main_isimip3b
# ============================================================================
# Main processing workflow: load spatial patterns, load timeseries, scale,
# write outputs, and generate diagnostics.
#
# Args:
#   crop: Crop name (e.g., "mai" for maize)
#   scenario: "histsoc" (historical) or SSP scenario (e.g., "ssp585")
#   iam: IAM for future scenarios, as in the input file names (e.g., "image")
#   gcm: GCM for future scenarios, as in the input file names (e.g., "gfdl-esm4")
#
# Details:
#   - For histsoc: scales and writes 1850–2014
#   - For future: reads only the base_year slice of the historical time series
#     (the scaling baseline) plus the 2015–2100 future series; scales and
#     writes 2015–2100
#   - Applies each method in scaling_methods (production: lambda only)
#   - Outputs NetCDF and diagnostic plots
# ============================================================================
main_isimip3b <- function(crop, scenario, iam = NULL, gcm = NULL) {
  
  print(paste("Processing crop:", crop, "scenario:", scenario))
  if (!is.null(iam)) print(paste("IAM:", iam, "GCM:", gcm))
  
  # get input file name
  input_crop <- crop_to_inputfile[[crop]]
  input_file <- paste0(base_path_5min, "/", input_crop, "Napprate_gadm_subnational.nc")
  
  # check if file exists
  if (!file.exists(input_file)) {
    print(paste("Input file does not exist:", input_file))
    return()
  }
  
  # load spatial pattern
  print(paste("Loading spatial pattern from", input_file))
  nc_spatial <- nc_open(input_file)
  
  # get spatial data
  spatial_data <- ncvar_get(nc_spatial, varid = paste0(input_crop, "Napprate"))
  lon_5min <- ncvar_get(nc_spatial, varid = "longitude")
  lat_5min <- ncvar_get(nc_spatial, varid = "latitude")
  
  spatial_data <- mask_fill_values(spatial_data, nc_spatial, paste0(input_crop, "Napprate"))
  
  # handle 2D or 3D data (if only 1 time step, drop the time dimension)
  if (length(dim(spatial_data)) == 3) {
    spatial_data_2d <- spatial_data[, , 1]
  } else {
    spatial_data_2d <- spatial_data
  }
  
  # get attributes for output
  var_atts <- ncatt_get(nc_spatial, varid = paste0(input_crop, "Napprate"))
  
  nc_close(nc_spatial)
  
  # aggregate to 0.5 degree
  print("Aggregating to 0.5 degree resolution")
  agg_result <- aggregate_to_halfdegree(spatial_data_2d, lon_5min, lat_5min)
  base_rate <- agg_result$data
  lon_halfdeg <- agg_result$lon
  lat_halfdeg <- agg_result$lat
  
  # load time series - for future scenarios, combine with historical data
  base_timeseries <- NULL
  if (scenario == "histsoc") {
    ts_file <- paste0(base_path_timeseries, "/histsoc/n-fertilizer-5crops_histsoc_annual_1850_2014.nc")
    start_year_ts <- 1850
    end_year_ts <- 2014
    ts_data_list <- list()
  } else {
    # For future scenarios, we only need the historical base-year slice for
    # scaling, plus the future time series for the years we actually compute.
    ts_file_hist <- paste0(base_path_timeseries, "/histsoc/n-fertilizer-5crops_histsoc_annual_1850_2014.nc")
    ts_file_future <- paste0(base_path_timeseries, "/", scenario, "soc-adapt/n-fertilizer-5crops_",
                           iam, "_", gcm, "_", scenario, "_annual_2015_2100.nc")

    # Load the historical base-year slice only, not the full
    # 1850-2014 series. This avoids computing/scaling historical years in
    # future scenario tasks.
    funcgroup <- crop_to_funcgroup[[crop]]
    print(paste("Loading historical base-year slice from", ts_file_hist))
    base_timeseries <- read_timeseries_year_slice(ts_file_hist, funcgroup, base_year, 1850)
  }
  
  # Load future or histsoc data
  if (scenario == "histsoc") {
    ts_file <- ts_file
  } else {
    ts_file <- ts_file_future
  }
  
  if (!file.exists(ts_file)) {
    print(paste("Time series file does not exist:", ts_file))
    return()
  }
  
  print(paste("Loading time series from", ts_file))
  nc_ts <- nc_open(ts_file)
  
  # List available variables for debugging
  var_names <- names(nc_ts$var)
  print(paste("Available variables in time series file:", paste(var_names, collapse = ", ")))
  
  # get functional group for this crop
  funcgroup <- crop_to_funcgroup[[crop]]
  print(paste("Looking for variable:", funcgroup))
  
  # Check if variable exists, if not try alternative names
  # ISIMIP3b files use different naming: histsoc = fertl_<type>, future = <type>_fertl
  if (!(funcgroup %in% var_names)) {
    # Try swapping prefix/suffix format
    if (startsWith(funcgroup, "fertl_")) {
      # Try <type>_fertl format
      alt_name <- paste0(gsub("fertl_", "", funcgroup), "_fertl")
    } else {
      # Try fertl_<type> format
      alt_name <- paste0("fertl_", gsub("_fertl", "", funcgroup))
    }
    
    if (alt_name %in% var_names) {
      print(paste("Variable", funcgroup, "not found, using", alt_name, "instead"))
      funcgroup <- alt_name
    } else {
      print(paste("ERROR: Neither", funcgroup, "nor", alt_name, "found in file"))
      print(paste("Please check the file structure. Available variables are:", paste(var_names, collapse = ", ")))
      nc_close(nc_ts)
      return()
    }
  }
  
  nc_close(nc_ts)
  
  # load time series data [lon, lat, time]: fill values masked, lat ascending
  # to match aggregate_to_halfdegree's output convention
  ts_data <- read_timeseries_nc(ts_file, funcgroup)$data
  print(paste("Future TS dims:", paste(dim(ts_data), collapse = "x")))
  
  # Combine historical and future data if needed
  if (scenario != "histsoc") {
    print("Using future time series only for scaling; historical base-year slice was loaded separately")
    end_year_ts <- 2100
    start_year_ts <- 2015
  } else {
    start_year_ts <- 1850
    end_year_ts <- 2014
  }
  
  # Loop over configured scaling methods from settings.
  for (method in scaling_methods) {
    print(paste("\n=================================================="))
    print(paste("Processing with method:", method))
    print(paste("==================================================\n"))
    
    # scale the data
    print(paste("Scaling with time series using method:", method))
    scaled_data <- scale_with_timeseries(base_rate, ts_data, base_year, start_year_ts, end_year_ts,
                       method = method, base_timeseries = base_timeseries)
    
    # create output directory for diagnostics
    if (scenario == "histsoc") {
      output_dir <- paste0(output_base_path, "/", scenario, "/", method)
    } else {
      output_dir <- paste0(output_base_path, "/", scenario, "soc-adapt/", method)
    }
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

    # Run tests
    print("Running validation tests...")
    test_scaling(scaled_data, ts_data, base_rate, start_year_ts, base_year, method = method)
    
    # The plots can come before or after the NetCDF writes: write_fertilizer_netcdf() doesn't modify scaled_data
    print("Creating diagnostic plots...")
    plot_diagnostics(base_rate, scaled_data, ts_data, lon_halfdeg, lat_halfdeg,
            start_year_ts, end_year_ts, crop, scenario, output_dir, method = method,
            spatial_data_5min = spatial_data_2d, lon_5min = lon_5min, lat_5min = lat_5min,
          iam = iam, gcm = gcm,
          base_timeseries_override = base_timeseries)
    
    # Write output file(s)
    write_netcdf_file <- function(data_slice, yr_start, yr_end, out_file) {
      print(paste("Writing output to", out_file))

      dim_time <- ncdim_def("time", paste("years since", yr_start - 1, "-1-1 00:00:00"),
                           (yr_start:yr_end) - (yr_start - 1))

      write_fertilizer_netcdf(data_slice, lon_halfdeg, lat_halfdeg, dim_time, out_file, crop,
        list(source = "Scaled from Mueller et al. fertilizer data and ISIMIP3b time series",
             contact = "info@pik-potsdam.de",
             institution = "Potsdam Institute for Climate Impact Research",
             base_year = base_year,
             scaling_method = method,
             creation_date = as.character(Sys.Date())))
    }
    
    # Write file(s) depending on scenario
    if (scenario == "histsoc") {
      # Just write histsoc file
      output_file <- paste0(output_base_path, "/", scenario, "/", method, "/n-fertilizer_", crop,
               "_", scenario, "_", method, "_annual_1850_2014.nc")
      write_netcdf_file(scaled_data, 1850, 2014, output_file)
    } else {
      # Write future file only. The dedicated histsoc task is the only place
      # that computes and writes the historical output.
      future_idx_start <- (2015 - start_year_ts) + 1
      future_idx_end <- dim(scaled_data)[3]
      scaled_future <- scaled_data[, , future_idx_start:future_idx_end]

      output_file_future <- paste0(output_base_path, "/", scenario, "soc-adapt/", method, 
                  "/n-fertilizer_", crop, "_", iam, "_", gcm, "_", scenario, 
                  "_", method, "_annual_2015_2100.nc")
      write_netcdf_file(scaled_future, 2015, 2100, output_file_future)
    }
    
  }  # End of method loop

  # Compare relative vs lambda outputs only when both methods were produced.
  if (all(c("relative", "lambda") %in% scaling_methods)) {
    comparison_dir <- if (scenario == "histsoc") {
      paste0(output_base_path, "/", scenario)
    } else {
      paste0(output_base_path, "/", scenario, "soc-adapt")
    }
    compare_relative_lambda(crop, scenario, iam, gcm, output_dir = comparison_dir)
  } else {
    print("Skipping compare_relative_lambda because both 'relative' and 'lambda' are not enabled")
  }

  print(paste("Completed processing for", crop, scenario))
}


# ============================================================================
# FUNCTION: compare_relative_lambda
# ============================================================================
# Create comparison plots between relative and lambda scaling methods
# Includes maps and scatter plots for multiple years
#
# Args:
#   crop: Crop name
#   scenario: Scenario name (histsoc or ssp)
#   iam: IAM model name (NULL for histsoc)
#   gcm: GCM name (NULL for histsoc)
#   output_dir: Directory to save comparison plots
#
# Builds the ISIMIP3b file paths, then delegates reading and plotting to
# compare_relative_lambda_files() with ref_year = base_year (the settings global).
# ============================================================================
compare_relative_lambda <- function(crop, scenario, iam = NULL, gcm = NULL, output_dir) {
  old_opts <- options(preferRaster = TRUE)
  on.exit(options(old_opts), add = TRUE)
  
  print(paste("====== DIAGNOSTIC: Starting compare_relative_lambda for", crop, scenario, "======"))
  
  # Determine output filenames
  if (scenario == "histsoc") {
    rel_file <- paste0(output_base_path, "/histsoc/relative/n-fertilizer_", crop,
               "_histsoc_relative_annual_1850_2014.nc")
    lambda_file <- paste0(output_base_path, "/histsoc/lambda/n-fertilizer_", crop,
                "_histsoc_lambda_annual_1850_2014.nc")
    start_year <- 1850
    end_year <- 2014
  } else {
    rel_file <- paste0(output_base_path, "/", scenario, "soc-adapt/relative/n-fertilizer_", crop,
               "_", iam, "_", gcm, "_", scenario, "_relative_annual_2015_2100.nc")
    lambda_file <- paste0(output_base_path, "/", scenario, "soc-adapt/lambda/n-fertilizer_", crop,
                "_", iam, "_", gcm, "_", scenario, "_lambda_annual_2015_2100.nc")
    start_year <- 2015
    end_year <- 2100
  }
  
  # Check files exist
  if (!file.exists(rel_file)) {
    print(paste("Relative file not found:", rel_file))
    return()
  }
  if (!file.exists(lambda_file)) {
    print(paste("Lambda file not found:", lambda_file))
    return()
  }
  
  # Create comparison PDF
  plot_file <- paste0(output_dir, "/comparison_relative_lambda_", crop, 
                      ifelse(scenario == "histsoc", "_histsoc.pdf",
                             paste0("_", scenario, "_", iam, "_", gcm, ".pdf")))
  
  compare_relative_lambda_files(rel_file, lambda_file, list(start_year:end_year),
                                paste0("fertl_", crop), crop, plot_file,
                                ref_year = base_year)
}

# ============================================================================
# FUNCTION: aggregate_to_halfdegree
# ============================================================================
# Aggregate spatial data from 5 arcmin to 0.5 degree resolution
#
# Args:
#   data_5min: Array of data at 5 arcmin resolution [4320 x 2160, lon x lat]
#   lon_5min: Longitude values for 5 arcmin grid
#   lat_5min: Latitude values for 5 arcmin grid
#
# Returns:
#   List with:
#     data: Aggregated data at 0.5 degree [720 x 360]
#     lon: Longitude values for 0.5 degree grid
#     lat: Latitude values for 0.5 degree grid
#
# Method:
#   Averages 6x6 blocks (36 cells) into single 0.5 degree cells
#   NA values are ignored in averaging (unless all NA)
# ============================================================================
aggregate_to_halfdegree <- function(data_5min, lon_5min, lat_5min) {
  # input: 4320 x 2160 (5 arcmin)
  # output: 720 x 360 (0.5 degree)
  # aggregation factor: 6 cells in each direction (6x6 = 36 cells per output cell)

  nlon_out <- 720
  nlat_out <- 360
  agg_factor <- 6

  # The reshape below would silently scramble or recycle wrongly shaped input.
  nlon_in <- nlon_out * agg_factor
  nlat_in <- nlat_out * agg_factor
  if (length(dim(data_5min)) != 2 ||
      !isTRUE(all(as.integer(dim(data_5min)) == c(nlon_in, nlat_in)))) {
    stop("aggregate_to_halfdegree: data_5min must be ", nlon_in, " x ", nlat_in,
         " [lon, lat], got ", paste(dim(data_5min), collapse = " x "), ".")
  }
  if (length(lon_5min) != nlon_in) {
    stop("aggregate_to_halfdegree: lon_5min must have length ", nlon_in,
         ", got ", length(lon_5min), ".")
  }
  if (length(lat_5min) != nlat_in) {
    stop("aggregate_to_halfdegree: lat_5min must have length ", nlat_in,
         ", got ", length(lat_5min), ".")
  }

  # Derive output coordinates by averaging each 6-cell block of the input
  # coordinates rather than synthesizing from scratch, so we inherit
  # whatever convention the input file uses (Mueller 5-min files are
  # north->south).
  lon_halfdeg <- block_centres(lon_5min, agg_factor)
  lat_halfdeg <- block_centres(lat_5min, agg_factor)

  data_halfdeg <- matrix(colMeans(block_columns(data_5min, agg_factor), na.rm = TRUE),
                         nrow = nlon_out, ncol = nlat_out)
  # colMeans(., na.rm = TRUE) returns NaN for an all-NA column; rewrite
  # those to NA so missing data stays missing.
  data_halfdeg[is.nan(data_halfdeg)] <- NA

  # Canonicalize to ascending lat with data aligned south->north along the
  # lat axis. This gives downstream code (write_fertilizer_netcdf, plot helpers,
  # fields::image.plot) an unambiguous contract regardless of which
  # convention the input file used. rev() only fixes the case where the
  # input is monotonically descending; a non-monotonic lat axis would
  # silently pass through, so verify strict ascending order after.
  res <- lat_to_ascending(data_halfdeg, lat_halfdeg, "aggregate_to_halfdegree")
  data_halfdeg <- res$data
  lat_halfdeg <- res$lat
  # lon_halfdeg is taken directly from the input with no canonicalization,
  # so a non-monotonic input lon would silently propagate. Production
  # 5-min files are monotonic; this catches a corrupted or hand-built input.
  stop_unless_ascending(lon_halfdeg, "aggregate_to_halfdegree: lon_halfdeg")

  return(list(data = data_halfdeg, lon = lon_halfdeg, lat = lat_halfdeg))
}

# ==========================================================================
# FUNCTION: read_timeseries_year_slice
# ==========================================================================
# Read a single [lon, lat] year slice (fill values masked, lat ascending) from
# a time-series NetCDF without loading the full time axis into memory. The
# time step is year - file_start_year + 1; a year outside the file's time axis
# stops with "Year <year> is outside the time series range in <file>" (followed
# by read_timeseries_nc()'s own message). Other read errors pass through.
# ==========================================================================
read_timeseries_year_slice <- function(ts_file, var_name, year, file_start_year) {
  slice_idx <- year - file_start_year + 1
  ts <- tryCatch(
    read_timeseries_nc(ts_file, var_name, slice_idx, 1),
    error = function(e) {
      if (startsWith(conditionMessage(e), "Time steps ")) {
        stop(paste0("Year ", year, " is outside the time series range in ",
                    ts_file, " (", conditionMessage(e), ")"), call. = FALSE)
      }
      stop(e)
    }
  )
  timeseries_slice(ts$data, 1)
}
