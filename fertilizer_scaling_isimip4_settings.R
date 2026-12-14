# ============================================================================
# Settings for fertilizer_scaling_isimip4.R (ISIMIP4a/4b groups I and II)
# ============================================================================
# Every name defined here starts with "isimip4", so this file can be
# sourced next to fertilizer_scaling_isimip3b_settings.R (ISIMIP3b) in the test
# suite without either clobbering the other. Libraries, the crop list and
# the crop types come from fertilizer_scaling_common_settings.R.
# Also sourced by tools/render_isimip4_diagnostics_png.R.
# Side-effect-light: assignments only, after sourcing the shared settings.
# ============================================================================

source("fertilizer_scaling_common_settings.R")

# input/output paths (override via .Renviron; see DEVELOPMENT.md)
isimip4_gapfilled_path   <- Sys.getenv("FERT4_GAPFILLED_PATH",   "./data/inputs/npkgrids_gapfilled")
isimip4_ts_roots <- list(
  "4a" = Sys.getenv("FERT4_ISIMIP4A_PATH", "./data/inputs/isimip4a_files"),
  "4b" = Sys.getenv("FERT4_ISIMIP4B_PATH", "./data/inputs/isimip4b_files")
)
isimip4_output_base_path <- Sys.getenv("FERT4_OUTPUT_BASE_PATH", "./data/outputs/isimip4")

isimip4_gapfilled_file_pattern <- "NPKGRIDS_0p5deg_gapfilled_%s.nc"

# Modal 0.5 degree country codes (an rds written by the gap-fill stage next to
# the products it builds, with lon/lat in its attributes). fill_missing_national()
# needs them to average the scaled output per country. FERT4_COUNTRY_MASK points
# at a copy elsewhere.
isimip4_country_mask_file <- Sys.getenv(
  "FERT4_COUNTRY_MASK", file.path(isimip4_gapfilled_path, "country_mask_0p5deg.rds"))


# GGCMI crop -> ISIMIP4 time-series variable ("<cft>_fertl")
isimip4_crop_to_funcgroup <- lapply(ggcmi_crop_to_cft, function(cft) paste0(cft, "_fertl"))

isimip4_base_year <- 2020

# scaling methods to run (production: lambda only; edit here for manual control)
isimip4_scaling_methods <- c("lambda")  #c("relative", "lambda")

# Every run takes TS(base year) and the lambda delayed-anchor search series
# from this one file, so all ISIMIP4 outputs share one set of per-cell
# parameters (no breaks between histsoc and futures).
isimip4_anchor <- list(
  root  = "4b",
  file  = "histsoc/n-fertilizer-5crops_histsoc_30arcmin_annual_1850_2021.nc",
  years = 1850:2021
)

# Runs: one SLURM task per crop x run. inputs: time-series files (relative
# to isimip4_ts_roots[[root]]) concatenated in order. outputs: one file per
# entry, mirroring the ISIMIP file named in template (same directory, years
# and time axis). fixed_year = NA writes the computed series; a year writes
# that year's slice repeated over the template's years.
isimip4_runs <- list(
  "4a-histsoc" = list(
    root = "4a",
    inputs = list(
      list(file = "histsoc/n-fertilizer-5crops_histsoc_30arcmin_annual_1850_1900.nc", years = 1850:1900),
      list(file = "histsoc/n-fertilizer-5crops_histsoc_30arcmin_annual_1901_2025.nc", years = 1901:2025)
    ),
    outputs = list(
      list(template = "histsoc/n-fertilizer-5crops_histsoc_30arcmin_annual_1850_1900.nc", years = 1850:1900, fixed_year = NA),
      list(template = "histsoc/n-fertilizer-5crops_histsoc_30arcmin_annual_1901_2025.nc", years = 1901:2025, fixed_year = NA),
      list(template = "1901soc/n-fertilizer-5crops_1901soc_30arcmin_annual_1850_1900.nc", years = 1850:1900, fixed_year = 1901),
      list(template = "1901soc/n-fertilizer-5crops_1901soc_30arcmin_annual_1901_2025.nc", years = 1901:2025, fixed_year = 1901),
      list(template = "2021soc/n-fertilizer-5crops_2021soc_30arcmin_annual_1850_1900.nc", years = 1850:1900, fixed_year = 2021),
      list(template = "2021soc/n-fertilizer-5crops_2021soc_30arcmin_annual_1901_2025.nc", years = 1901:2025, fixed_year = 2021)
    )
  ),
  "4b-histsoc" = list(
    root = "4b",
    inputs = list(
      list(file = "histsoc/n-fertilizer-5crops_histsoc_30arcmin_annual_1850_2021.nc", years = 1850:2021)
    ),
    outputs = list(
      list(template = "histsoc/n-fertilizer-5crops_histsoc_30arcmin_annual_1850_2021.nc", years = 1850:2021, fixed_year = NA),
      list(template = "1850soc/n-fertilizer-5crops_1850soc_30arcmin_annual_1850_2021.nc", years = 1850:2021, fixed_year = 1850),
      list(template = "2021soc/n-fertilizer-5crops_2021soc_30arcmin_annual_2022_2100.nc", years = 2022:2100, fixed_year = 2021)
    )
  ),
  "4b-ssp1vlsoc-noadapt" = list(
    root = "4b",
    inputs = list(
      list(file = "ssp1vlsoc-noadapt/n-fertilizer-5crops_ssp1vl_30arcmin_annual_2022_2100.nc", years = 2022:2100)
    ),
    outputs = list(
      list(template = "ssp1vlsoc-noadapt/n-fertilizer-5crops_ssp1vl_30arcmin_annual_2022_2100.nc", years = 2022:2100, fixed_year = NA)
    )
  ),
  "4b-ssp3hsoc-noadapt" = list(
    root = "4b",
    inputs = list(
      list(file = "ssp3hsoc-noadapt/n-fertilizer-5crops_ssp3h_30arcmin_annual_2022_2100.nc", years = 2022:2100)
    ),
    outputs = list(
      list(template = "ssp3hsoc-noadapt/n-fertilizer-5crops_ssp3h_30arcmin_annual_2022_2100.nc", years = 2022:2100, fixed_year = NA)
    )
  )
)
