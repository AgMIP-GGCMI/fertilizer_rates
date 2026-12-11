#!/usr/bin/env Rscript
#
# tools/diag_box.R -- dump raw values for a lon/lat box to find why a region is
# NA. For each 0.5deg cell in the box it prints, for one crop / N: the stats
# over its AGG_FACTOR x AGG_FACTOR native cells (rates from NPKGRIDS, the
# WEIGHT_VAR area from CROPGRIDS), the aggregated rate, the gap-filled rate and
# level, and the country code.
#
# Run (outside the sandbox): source this file after editing the box settings.
#   source("tools/diag_box.R")
#
# Requires: ncdf4.

if (!requireNamespace("ncdf4", quietly = TRUE)) stop("package 'ncdf4' required")
suppressMessages(library(ncdf4))

# ---- tool-specific settings -------------------------------------------------
CROP <- "wheat"
LON_RANGE <- c(29, 33)      # Nile: c(29,33); Iraq: c(40,48)
LAT_RANGE <- c(24, 32)      # Nile: c(24,32); Iraq: c(30,36)

# npkgrids_pipeline_settings.R is pure definitions + Sys.getenv(), so it
# is always read fresh: a long-lived R session can never work from stale
# settings variables.
.np_cfg <- "npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg)) .np_cfg <- "../npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg))
  stop("npkgrids_pipeline_settings.R not found - run from the repository root")
source(.np_cfg)
rvar <- paste0(NUTRIENT, "rate")
lonr <- sort(LON_RANGE); latr <- sort(LAT_RANGE)

# native inputs of the version the raw directories' data.json names, so what is
# dumped here is what the products were built from
npk_f <- npk_file_for(npk_crop_files(NPKGRIDS_DIR, "NPKGRIDS", "NPKGRIDS"), CROP)
cg_f  <- npk_file_for(npk_crop_files(CROPGRIDS_DIR, "CROPGRIDS", "CROPGRIDS"), CROP)
if (is.null(npk_f) || is.null(cg_f))
  stop("no ", if (is.null(npk_f)) "NPKGRIDS" else "CROPGRIDS",
       " file for crop ", sQuote(CROP), " of the pinned version")

read_grid <- function(file, var, label) {
  n <- npk_open(file, label); on.exit(nc_close(n))
  lon <- ncvar_get(n, "lon"); lat <- ncvar_get(n, "lat")
  v <- orient_lonlat(ncvar_get(n, var), lon, lat, paste0(basename(file), " ", var))
  list(v = v, lon = as.numeric(lon), lat = as.numeric(lat))
}

rat  <- read_grid(npk_f, rvar, "native rate")            # (lon,lat)
hv   <- read_grid(cg_f, WEIGHT_VAR, "native area")       # (lon,lat)
agg_file <- file.path(AGG_DIR, sprintf("NPKGRIDS_0p5deg_%s.nc", CROP))
agg  <- read_grid(agg_file, rvar, "aggregated rate")
aggHv <- read_grid(agg_file, WEIGHT_VAR, "aggregated area")$v
gf_f <- file.path(GAP_DIR, sprintf("NPKGRIDS_0p5deg_gapfilled_%s.nc", CROP))
gf   <- read_grid(gf_f, rvar, "gap-filled rate")
lvl  <- read_grid(gf_f, "gapfill_level", "gap-fill level")
# the shared mask build, read-only (gap-fill owns that cache)
cm   <- npk_country_mask(agg$lon, agg$lat, AGG_FACTOR, write_cache = FALSE)

# native cells whose centre lies inside each 0.5deg cell centre (+/- 0.25)
lon_in <- lapply(agg$lon, function(q) which(abs(rat$lon - q) < 0.25))
lat_in <- lapply(agg$lat, function(q) which(abs(rat$lat - q) < 0.25))

cat(sprintf("crop=%s nut=%s box lon[%g,%g] lat[%g,%g]  native dlon=%.3f nlon=%d nlat=%d\n",
            CROP, NUTRIENT, lonr[1], lonr[2], latr[1], latr[2],
            if (length(rat$lon) > 1) abs(rat$lon[2] - rat$lon[1]) else NA,
            length(rat$lon), length(rat$lat)))
cat(sprintf("%-7s %-7s | %4s %4s %4s %5s %6s | %5s %5s | %8s %8s %8s %4s %3s\n",
            "lon", "lat", "nVal", "nNA", "nNeg", "nMin", "nMax",
            "hv>0", "hvMax", "aggRate", "gfRate", "aggHv", "code", "lvl"))
lonk <- which(agg$lon >= lonr[1] & agg$lon <= lonr[2])
latm <- which(agg$lat >= latr[1] & agg$lat <= latr[2])
summarize_axis <- function(v, nm) sprintf("%s: n=%d NA=%d range[%s %s] first=%s",
  nm, length(v), sum(is.na(v)),
  format(min(v, na.rm = TRUE)), format(max(v, na.rm = TRUE)),
  paste(utils::head(v, 3), collapse = ","))
cat(summarize_axis(agg$lon, "agg$lon"), "\n")
cat(summarize_axis(agg$lat, "agg$lat"), "\n")
cat(summarize_axis(rat$lat, "native$lat"), "\n")
cat(sprintf("latm indices=%s -> agg$lat=%s\n",
            paste(latm, collapse = ","), paste(agg$lat[latm], collapse = ",")))
fmt <- function(x) if (all(is.na(x))) "NA" else format(x, trim = TRUE, digits = 3)
for (ii in lonk) for (jj in latm) {
  nb <- lon_in[[ii]]; mb <- lat_in[[jj]]
  blk <- rat$v[nb, mb, drop = FALSE]; hvb <- hv$v[nb, mb, drop = FALSE]
  code <- cm[ii, jj]; lv <- lvl$v[ii, jj]
  cat(sprintf("%-7.2f %-7.2f | %4d %4d %4d %5s %6s | %5d %5s | %8.2f %8.2f %8.1f %4s %3s\n",
              agg$lon[ii], agg$lat[jj],
              sum(blk >= 0, na.rm = TRUE), sum(is.na(blk)), sum(blk < 0, na.rm = TRUE),
              fmt(min(blk, na.rm = TRUE)), fmt(max(blk, na.rm = TRUE)),
              sum(hvb > 0, na.rm = TRUE), fmt(max(hvb, na.rm = TRUE)),
              agg$v[ii, jj], gf$v[ii, jj], aggHv[ii, jj],
              if (is.finite(code)) format(code, trim = TRUE) else "NA",
              if (is.finite(lv)) as.character(lv) else "NA"))
}
