#!/usr/bin/env Rscript
# ============================================================================
# regenerate_netcdf_baselines.R
# ============================================================================
# Regenerate the NetCDF regression baselines in tests/testthat-slow/baselines/
# after an intentional change to a round's numeric output. Can be invoked from
# any working directory: the repo root is resolved from the script's own path.
#
# Usage:
#   Rscript tools/regenerate_netcdf_baselines.R <round> [--out-dir <dir>]
#     <round>    isimip3b | isimip4
#     --out-dir  where to write the baselines (default
#                tests/testthat-slow/baselines)
#
# Each round first runs the round's main function for maize with both scaling
# methods enabled (overridden after sourcing the settings, which enable only
# lambda), writing the full outputs to a temporary directory (never
# FERT_OUTPUT_BASE_PATH or FERT4_OUTPUT_BASE_PATH), then slices 3 time steps
# of each method's series output into the baseline files:
#   isimip3b: mai ssp126 image gfdl-esm4, first 3 steps (2015-2017), two files
#             n-fertilizer_mai_image_gfdl-esm4_ssp126_<method>_annual_2015_2017.nc
#   isimip4:  mai 4b-histsoc, last 3 steps (2019-2021), and mai
#             4b-ssp1vlsoc-noadapt, first 3 steps (2022-2024), four files
#             n-fertilizer_mai_histsoc_<method>_30arcmin_annual_2019_2021.nc
#             n-fertilizer_mai_ssp1vl_<method>_30arcmin_annual_2022_2024.nc
# Every variable, dimension (including the time calendar), and global
# attribute of the source is kept, and a history note records the slice.
#
# Commit the regenerated files together with the change that caused them (and
# the updated PNG snapshots; see tools/accept_diagnostics_baseline.R).
# ============================================================================

usage <- function() {
  stop("Usage: Rscript tools/regenerate_netcdf_baselines.R <round> [--out-dir <dir>]\n",
       "  <round> is isimip3b or isimip4; --out-dir defaults to tests/testthat-slow/baselines",
       call. = FALSE)
}

args <- commandArgs(trailingOnly = TRUE)
out_dir_arg <- NULL
if (length(args) >= 3 && args[2] == "--out-dir" && length(args) == 3) {
  out_dir_arg <- args[3]
  args <- args[1]
}
if (length(args) != 1 || !(args[1] %in% c("isimip3b", "isimip4"))) usage()
round <- args[1]

file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", file_arg)), ".."))

out_dir <- if (is.null(out_dir_arg)) {
  file.path(repo_root, "tests", "testthat-slow", "baselines")
} else {
  dir.create(out_dir_arg, showWarnings = FALSE, recursive = TRUE)
  normalizePath(out_dir_arg)
}

# The settings' input paths default to ./data/..., relative to the repo root.
setwd(repo_root)
# When started from another directory, where .Rprofile isn't read, activate
# renv as the repo root would: it loads the project library and the project's
# .Renviron (the input paths the ISIMIP3b round needs). activate.R does
# nothing when RENV_CONFIG_AUTOLOADER_ENABLED is false.
if (file.exists("renv/activate.R") && !("renv" %in% loadedNamespaces())) {
  source("renv/activate.R")
}
suppressPackageStartupMessages(library(ncdf4))

# ----------------------------------------------------------------------------
# slice_netcdf
# ----------------------------------------------------------------------------
# Write the first 3 (or, with last = TRUE, the last 3) time steps of the first
# variable of src to dst, keeping every variable, dimension, and global attribute, and add
# a history global attribute noting the slice. Variable and dimension
# attributes that ncvar_def()/ncdim_def() write themselves (units, _FillValue,
# long_name, calendar) are passed to them; the rest are copied with ncatt_put().
# ----------------------------------------------------------------------------
slice_netcdf <- function(src, dst, last = FALSE) {
  if (!file.exists(src)) stop("run produced no output: ", src, call. = FALSE)
  in_nc <- nc_open(src)
  var_name <- names(in_nc$var)[1]
  time_full <- ncvar_get(in_nc, "time")
  first_step <- if (last) length(time_full) - 2 else 1
  idx <- first_step:(first_step + 2)
  coords <- list(lon = ncvar_get(in_nc, "lon"), lat = ncvar_get(in_nc, "lat"),
                 time = time_full[idx])
  dim_atts <- lapply(names(coords), function(d) ncatt_get(in_nc, d))
  names(dim_atts) <- names(coords)
  data <- ncvar_get(in_nc, var_name, start = c(1, 1, first_step), count = c(-1, -1, 3))
  var_atts <- ncatt_get(in_nc, var_name)
  glb_atts <- ncatt_get(in_nc, 0)
  nc_close(in_nc)

  dims <- lapply(names(coords), function(d) {
    a <- dim_atts[[d]]
    ncdim_def(d, if (is.null(a$units)) "" else a$units, coords[[d]],
              calendar = if (is.null(a$calendar)) NA else a$calendar,
              longname = if (is.null(a$long_name)) d else a$long_name)
  })
  names(dims) <- names(coords)
  ncv <- ncvar_def(name = var_name, units = var_atts$units, dim = unname(dims),
                   missval = var_atts$`_FillValue`, prec = "float",
                   longname = var_atts$long_name, compression = 6, verbose = FALSE)
  out_nc <- nc_create(dst, list(ncv), verbose = FALSE)
  ncvar_put(out_nc, ncv, data, start = c(1, 1, 1), count = c(-1, -1, 3))
  for (d in names(coords)) {
    for (a in setdiff(names(dim_atts[[d]]), c("units", "calendar", "long_name"))) {
      ncatt_put(out_nc, d, a, dim_atts[[d]][[a]])
    }
  }
  for (a in setdiff(names(var_atts), c("units", "_FillValue", "long_name"))) {
    ncatt_put(out_nc, var_name, a, var_atts[[a]])
  }
  for (a in names(glb_atts)) ncatt_put(out_nc, 0, a, glb_atts[[a]])
  ncatt_put(out_nc, 0, "history", paste0(
    format(Sys.Date()), ": sliced time steps ", idx[1], "-", idx[3], " from ",
    basename(src), " for use as a regression baseline"))
  nc_close(out_nc)
  invisible(dst)
}

out_base <- tempfile("baseline-regen-")
methods <- c("relative", "lambda")

if (round == "isimip3b") {
  source("fertilizer_scaling_isimip3b_settings.R")
  scaling_methods <- methods
  output_base_path <- out_base
  source("fertilizer_scaling_common_functions.R")
  source("fertilizer_scaling_isimip3b_functions.R")
  main_isimip3b("mai", "ssp126", "image", "gfdl-esm4")
  for (m in methods) {
    slice_netcdf(
      file.path(out_base, "ssp126soc-adapt", m,
                sprintf("n-fertilizer_mai_image_gfdl-esm4_ssp126_%s_annual_2015_2100.nc", m)),
      file.path(out_dir, sprintf("n-fertilizer_mai_image_gfdl-esm4_ssp126_%s_annual_2015_2017.nc", m)),
      last = FALSE)
  }
} else {
  source("fertilizer_scaling_isimip4_settings.R")
  isimip4_scaling_methods <- methods
  isimip4_output_base_path <- out_base
  source("fertilizer_scaling_common_functions.R")
  source("fertilizer_scaling_isimip4_functions.R")
  for (run in c("4b-histsoc", "4b-ssp1vlsoc-noadapt")) {
    main_isimip4("mai", run)
    gc()
  }
  # src and dst patterns take the method.
  slices <- list(
    list(src = "isimip4b/histsoc/%s/n-fertilizer_mai_histsoc_%s_30arcmin_annual_1850_2021.nc",
         dst = "n-fertilizer_mai_histsoc_%s_30arcmin_annual_2019_2021.nc", last = TRUE),
    list(src = "isimip4b/ssp1vlsoc-noadapt/%s/n-fertilizer_mai_ssp1vl_%s_30arcmin_annual_2022_2100.nc",
         dst = "n-fertilizer_mai_ssp1vl_%s_30arcmin_annual_2022_2024.nc", last = FALSE))
  for (sl in slices) for (m in methods) {
    slice_netcdf(file.path(out_base, sprintf(sl$src, m, m)), file.path(out_dir, sprintf(sl$dst, m)),
                 last = sl$last)
  }
}
unlink(out_base, recursive = TRUE)
cat("Wrote baselines to", out_dir, "\n")
