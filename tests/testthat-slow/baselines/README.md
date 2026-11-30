# NetCDF regression baselines

Reference NetCDF outputs that `tests/testthat-slow/test-plot_diagnostics_regression.R` (its ssp126 block, ISIMIP3b) and `tests/testthat-slow/test-isimip4_png_regression.R` (ISIMIP4) compare against on every run, to catch unintended drift in the scripts' numeric output.

## Contents

ISIMIP3b:

| File | Scenario | Crop | IAM | GCM | Method | Years |
| --- | --- | --- | --- | --- | --- | --- |
| `n-fertilizer_mai_image_gfdl-esm4_ssp126_relative_annual_2015_2017.nc` | ssp126 | mai | image | gfdl-esm4 | relative | 2015–2017 |
| `n-fertilizer_mai_image_gfdl-esm4_ssp126_lambda_annual_2015_2017.nc`   | ssp126 | mai | image | gfdl-esm4 | lambda   | 2015–2017 |

Each ISIMIP3b file is a 720 × 360 × 3 (lon × lat × time) slice of the full 2015–2100 production output. All variable and dimension attributes (`units`, `_FillValue`, `long_name`, `scaling_method`, `base_year`, etc.) are preserved verbatim from the source. A `history` global attribute records the slicing operation.

ISIMIP4 (maize, both methods; the test reads the same variable, `fertl_mai`, from each run's output file):

| File | Run | Method | Years | Sliced from |
| --- | --- | --- | --- | --- |
| `n-fertilizer_mai_histsoc_relative_30arcmin_annual_2019_2021.nc` | 4b-histsoc | relative | 2019–2021 | `isimip4b/histsoc/relative/n-fertilizer_mai_histsoc_relative_30arcmin_annual_1850_2021.nc` |
| `n-fertilizer_mai_histsoc_lambda_30arcmin_annual_2019_2021.nc` | 4b-histsoc | lambda | 2019–2021 | `isimip4b/histsoc/lambda/n-fertilizer_mai_histsoc_lambda_30arcmin_annual_1850_2021.nc` |
| `n-fertilizer_mai_ssp1vl_relative_30arcmin_annual_2022_2024.nc` | 4b-ssp1vlsoc-noadapt | relative | 2022–2024 | `isimip4b/ssp1vlsoc-noadapt/relative/n-fertilizer_mai_ssp1vl_relative_30arcmin_annual_2022_2100.nc` |
| `n-fertilizer_mai_ssp1vl_lambda_30arcmin_annual_2022_2024.nc` | 4b-ssp1vlsoc-noadapt | lambda | 2022–2024 | `isimip4b/ssp1vlsoc-noadapt/lambda/n-fertilizer_mai_ssp1vl_lambda_30arcmin_annual_2022_2100.nc` |

Each ISIMIP4 file is a 720 × 360 × 3 slice with all attributes kept and a `history` attribute, like the ISIMIP3b ones. The histsoc baselines are the last 3 years of the run (around the base year 2020) rather than the first 3 (1850–1852), which are mostly zeros; the ssp1vl baselines are the first 3 years.

## Generating / updating

The baselines are sliced from freshly generated full outputs (`<out_base>/ssp126soc-adapt/<method>/n-fertilizer_mai_image_gfdl-esm4_ssp126_<method>_annual_2015_2100.nc`, where `out_base` is a temporary directory, see step 1). To regenerate after an intentional change to the script's output:

1. Produce fresh outputs of both methods. In an R session started in the repo root, run the following. Keep this same R session open for step 2, because `out_base` is a `tempfile()` path that exists only in this session:

   ```r
   source("fertilizer_scaling_settings.R")
   scaling_methods <- c("relative", "lambda")
   out_base <- tempfile("baseline-regen-")
   output_base_path <- out_base
   source("fertilizer_scaling_functions.R")
   main("mai", "ssp126", "image", "gfdl-esm4")
   ```

   Don't use `Rscript fertilizer_scaling_isimip3b.R mai ssp126 image gfdl-esm4` here. The production settings set `scaling_methods <- c("lambda")`, so that command (and `main()` without the override above) writes only the lambda output, and step 2 would re-slice a stale relative file from an earlier run. The overrides go after sourcing the settings so they aren't overwritten.

   The outputs go to the temporary `out_base` directory rather than to `FERT_OUTPUT_BASE_PATH` (which the `.Renviron` described in [Input data and paths](../../../DEVELOPMENT.md#input-data-and-paths) points at `data/outputs/`), so regenerating leaves your local `data/outputs/` untouched.
2. Re-slice both methods with the snippet below (run from the repo root, in the same R session as step 1):

   ```r
   library(ncdf4)
   for (m in c("relative", "lambda")) {
     src <- sprintf("%s/ssp126soc-adapt/%s/n-fertilizer_mai_image_gfdl-esm4_ssp126_%s_annual_2015_2100.nc", out_base, m, m)
     dst <- sprintf("tests/testthat-slow/baselines/n-fertilizer_mai_image_gfdl-esm4_ssp126_%s_annual_2015_2017.nc", m)
     in_nc <- nc_open(src)
     var_name <- names(in_nc$var)[1]
     lon <- ncvar_get(in_nc, "lon")
     lat <- ncvar_get(in_nc, "lat")
     time_full <- ncvar_get(in_nc, "time")
     time_units <- ncatt_get(in_nc, "time", "units")$value
     data <- ncvar_get(in_nc, var_name, start = c(1, 1, 1), count = c(-1, -1, 3))
     var_atts <- ncatt_get(in_nc, var_name)
     glb_atts <- ncatt_get(in_nc, 0)
     nc_close(in_nc)
     dim_lon <- ncdim_def("lon", "degrees_east", lon)
     dim_lat <- ncdim_def("lat", "degrees_north", lat)
     dim_time <- ncdim_def("time", time_units, time_full[1:3])
     ncv <- ncvar_def(name = var_name, units = var_atts$units,
                      dim = list(dim_lon, dim_lat, dim_time),
                      missval = var_atts$`_FillValue`, prec = "float",
                      longname = var_atts$long_name, compression = 6, verbose = FALSE)
     out_nc <- nc_create(dst, list(ncv), verbose = FALSE)
     ncvar_put(out_nc, ncv, data, start = c(1, 1, 1), count = c(-1, -1, 3))
     for (a in names(glb_atts)) ncatt_put(out_nc, 0, a, glb_atts[[a]])
     ncatt_put(out_nc, 0, "history", paste0(
       format(Sys.Date()),
       ": sliced first 3 time steps from ", basename(src),
       " for use as a regression baseline"))
     nc_close(out_nc)
   }
   ```

3. Commit both baselines together with a message explaining what changed in the script.

### ISIMIP4

Regenerate after an intentional change to the ISIMIP4 outputs. Accept the changed PNG snapshots too (`Rscript tools/accept_diagnostics_baseline.R isimip4_png_regression`).

1. Produce fresh outputs of both methods for both runs. In an R session started in the repo root (keep it open for step 2, because `out_base` is a `tempfile()` path):

   ```r
   source("fertilizer_scaling_isimip4_settings.R")
   isimip4_scaling_methods <- c("relative", "lambda")
   out_base <- tempfile("baseline-regen-")
   isimip4_output_base_path <- out_base
   source("fertilizer_scaling_functions.R")
   source("fertilizer_scaling_isimip4_functions.R")
   for (run in c("4b-histsoc", "4b-ssp1vlsoc-noadapt")) {
     main_isimip4("mai", run)
     gc()
   }
   ```

   The override goes after sourcing the settings, which set only `lambda`. The outputs go to a temporary directory, not `FERT4_OUTPUT_BASE_PATH`.
2. Re-slice with the snippet below (same session, repo root). It takes the last 3 time steps of the histsoc series and the first 3 of the ssp1vl series:

   ```r
   library(ncdf4)
   slices <- list(
     list(src = "isimip4b/histsoc/%s/n-fertilizer_mai_histsoc_%s_30arcmin_annual_1850_2021.nc", dst = "n-fertilizer_mai_histsoc_%s_30arcmin_annual_2019_2021.nc", last = TRUE),
     list(src = "isimip4b/ssp1vlsoc-noadapt/%s/n-fertilizer_mai_ssp1vl_%s_30arcmin_annual_2022_2100.nc", dst = "n-fertilizer_mai_ssp1vl_%s_30arcmin_annual_2022_2024.nc", last = FALSE))
   for (sl in slices) for (m in c("relative", "lambda")) {
     src <- file.path(out_base, sprintf(sl$src, m, m))
     dst <- file.path("tests/testthat-slow/baselines", sprintf(sl$dst, m))
     in_nc <- nc_open(src)
     var_name <- names(in_nc$var)[1]
     lon <- ncvar_get(in_nc, "lon")
     lat <- ncvar_get(in_nc, "lat")
     time_full <- ncvar_get(in_nc, "time")
     n_time <- length(time_full)
     idx <- if (sl$last) (n_time - 2):n_time else 1:3
     time_atts <- ncatt_get(in_nc, "time")
     data <- ncvar_get(in_nc, var_name, start = c(1, 1, idx[1]), count = c(-1, -1, 3))
     var_atts <- ncatt_get(in_nc, var_name)
     glb_atts <- ncatt_get(in_nc, 0)
     nc_close(in_nc)
     dim_lon <- ncdim_def("lon", "degrees_east", lon)
     dim_lat <- ncdim_def("lat", "degrees_north", lat)
     dim_time <- ncdim_def("time", time_atts$units, time_full[idx],
                           calendar = if (is.null(time_atts$calendar)) NA else time_atts$calendar,
                           longname = if (is.null(time_atts$long_name)) "time" else time_atts$long_name)
     ncv <- ncvar_def(name = var_name, units = var_atts$units,
                      dim = list(dim_lon, dim_lat, dim_time),
                      missval = var_atts$`_FillValue`, prec = "float",
                      longname = var_atts$long_name, compression = 6, verbose = FALSE)
     out_nc <- nc_create(dst, list(ncv), verbose = FALSE)
     ncvar_put(out_nc, ncv, data, start = c(1, 1, 1), count = c(-1, -1, 3))
     for (a in setdiff(names(time_atts), c("units", "calendar", "long_name"))) ncatt_put(out_nc, "time", a, time_atts[[a]])
     for (a in names(glb_atts)) ncatt_put(out_nc, 0, a, glb_atts[[a]])
     ncatt_put(out_nc, 0, "history", paste0(
       format(Sys.Date()),
       ": sliced time steps ", idx[1], "-", idx[3], " from ", basename(src),
       " for use as a regression baseline"))
     nc_close(out_nc)
   }
   ```

3. Commit the four baselines together with the updated snapshots and a message explaining what changed.

## When the comparison test fails

A failure means the script's 3-year slice of output drifted from the committed baseline. Decide whether the change is intentional:

- **Intentional** (e.g. you changed the scaling formula): regenerate the baselines (see above) and commit alongside the script change.
- **Unintentional**: bisect to find the regression. The PNG snapshot tests in `_snaps/plot_diagnostics_regression/` (ISIMIP3b) and `_snaps/isimip4_png_regression/` (ISIMIP4) likely also flag the change and can help localize it.
