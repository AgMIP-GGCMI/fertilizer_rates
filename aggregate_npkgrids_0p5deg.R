# ============================================================================
# Aggregate NPKGRIDS (0.05 deg) to 0.5 deg using CROPGRIDS growing areas
# ============================================================================
#
# Purpose:
#   Resample the crop-specific N / P2O5 / K2O fertilizer application rates
#   from NPKGRIDS (Nguyen et al. 2024, 0.05 deg) onto a 0.5 deg grid
#   (aggregation factor 10x10), weighting the rate by the harvested area of
#   the same crop from CROPGRIDS (Tang et al. 2023, 0.05 deg).
#
# Aggregation (per crop, per nutrient, per 0.5 deg cell = 10x10 native cells):
#   rate_out = sum_i(rate_i * area_i) / sum_i(area_i)   over cells with
#              area_i > 0 and a valid (non-negative) native rate.
#   An area-weighted mean of an application rate conserves the implied total
#   nutrient mass: rate_out * area_out == sum_i(rate_i * area_i), where
#   area_out = sum_i(area_i) is the aggregated harvested area.
#
# Input:
#   - NPKGRIDS  per-crop nc: vars Nrate / P2O5rate / K2Orate (kg-X/ha),
#                 missing/ocean coded as a negative value (Ocean = -1).
#   - CROPGRIDS per-crop nc: var harvarea (ha) used as the weight.
#   Both grids are WGS84 7200 (lon) x 3600 (lat), 0.05 deg, and share cell
#   centres, so they align without regridding.
#
# Output (one netCDF per crop, lon x lat = 720 x 360):
#   <NUT>rate for every nutrient in the shared settings NUTRIENTS list
#   (default: N only), area-weighted kg-X/ha, plus the aggregated harvested
#   area `harvarea` (ha, summed over the cell). NA where a cell has no growing area.
#
# Notes:
#   - The default CROPS <- "ggcmi" aggregates the 13 NPKGRIDS crops behind the
#     15 GGCMI crops; set CROPS <- "all" to aggregate all 173 and let the
#     selection happen downstream.
#   - Coordinates inherit the input convention; the latitude axis is then
#     canonicalized to ascending, matching aggregate_to_halfdegree().
# ============================================================================

# ----------------------------------------------------------------------------
# Settings: shared pipeline configuration (paths, crops, nutrient list)
# ----------------------------------------------------------------------------
# npkgrids_pipeline_settings.R is pure definitions + Sys.getenv(), so it
# is always read fresh: a long-lived R session can never work from stale
# settings variables.
.np_cfg <- "npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg)) .np_cfg <- "../npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg))
  stop("npkgrids_pipeline_settings.R not found - run from the repository root")
source(.np_cfg)
OUT_DIR <- AGG_DIR

library(ncdf4)

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

# ----------------------------------------------------------------------------
# Block aggregation helpers (lon is the fast axis, matching ncdf4 output)
# ----------------------------------------------------------------------------

# Sum each AGG_FACTOR x AGG_FACTOR block of a lon x lat array.
block_sum <- function(x, factor) {
  nlon <- nrow(x) / factor
  nlat <- ncol(x) / factor
  xa <- array(x, dim = c(factor, nlon, factor, nlat))
  rowSums(aperm(xa, c(2, 4, 1, 3)), dims = 2)
}

# Mean of an input coordinate vector over each consecutive block of `factor`.
block_coord <- function(coord, factor) {
  colMeans(matrix(coord, nrow = factor))
}

# Ensure a data array is laid out (lon, lat). lon and lat have distinct lengths
# (7200 vs 3600), so the orientation is unambiguous; this is the one grid issue
# that comparing the 1-D coordinate vectors cannot reveal.
orient_lonlat <- function(mat, lon, lat, label) {
  nr <- nrow(mat); nc <- ncol(mat); nl <- length(lon); na <- length(lat)
  if (nr == nl && nc == na) return(mat)
  if (nr == na && nc == nl) {
    message("orienting ", label, ": array was (lat,lon), transposing")
    return(t(mat))
  }
  stop(sprintf("%s dim %dx%d incompatible with lon %d x lat %d",
               label, nr, nc, nl, na))
}

# Area-weighted mean of a rate over each factor x factor block:
#   rate = sum(rate_i * area_i) / sum(area_i), over native cells that have a
#   harvested area (area_i > 0) and a valid rate (rate_i >= 0).
# A cell whose total weighted crop area is 0 (no crop, or no valid rate where
# there is crop) yields NA (division by zero); those cells are gap-filled
# downstream. Also returns the harvested area summed over the cell.
aggregate_rate_area <- function(rate, area, factor, debug = FALSE) {
  valid <- is.finite(rate) & rate >= 0 & is.finite(area) & area > 0
  num <- block_sum(ifelse(valid, rate * area, 0), factor)
  den <- block_sum(ifelse(valid, area, 0), factor)        # weighted crop area
  agg_rate <- matrix(NA_real_, nrow = nrow(den), ncol = ncol(den))
  has <- den > 0
  agg_rate[has] <- (num / den)[has]

  agg_area <- block_sum(ifelse(is.finite(area) & area > 0, area, 0), factor)
  if (debug) {
    cat(sprintf("   [dbg] cells area>0 & rate=%d | NA(no area or no rate)=%d | aggArea>0=%d\n",
      sum(has), sum(!has), sum(agg_area > 0, na.rm = TRUE)))
  }
  list(rate = agg_rate, area = agg_area)
}

# ----------------------------------------------------------------------------
# Locate per-crop input files (robust to the nesting inside the extracted zips)
# ----------------------------------------------------------------------------
crop_files <- function(dir, prefix) {
  f <- list.files(dir, pattern = paste0(prefix, ".*[.]nc$"),
                  full.names = TRUE, recursive = TRUE)
  crop <- sub(paste0(".*", prefix), "", f)
  crop <- sub("[.]nc$", "", crop)
  setNames(f, crop)
}

npk_files <- crop_files(NPKGRIDS_DIR, "NPKGRIDSv[0-9.]+_")
cg_files  <- crop_files(CROPGRIDS_DIR, "CROPGRIDSv[0-9.]+_")

crops <- if (identical(CROPS, "all")) sort(names(npk_files)) else
  if (identical(CROPS, "ggcmi")) GGCMI_CROPS else CROPS
crops <- crops[crops %in% names(npk_files)]
if (!length(crops))
  stop("no requested crops among the NPKGRIDS files in ", NPKGRIDS_DIR)
if (!all(crops %in% names(cg_files))) {
  stop("Missing CROPGRIDS files for: ",
       paste(setdiff(crops, names(cg_files)), collapse = ", "))
}

cat("Aggregating", length(crops), "crop(s) from",
    length(NUTRIENTS), "nutrient(s) at factor", AGG_FACTOR, "\n")

# ----------------------------------------------------------------------------
# Per-crop processing
# ----------------------------------------------------------------------------
for (idx in seq_along(crops)) {
  crop <- crops[idx]
  npk_f <- npk_files[[crop]]
  cg_f  <- cg_files[[crop]]

  nc <- nc_open(npk_f)
  lon <- ncvar_get(nc, "lon")
  lat <- ncvar_get(nc, "lat")
  rate_raw <- lapply(NUTRIENTS, function(n)
    orient_lonlat(ncvar_get(nc, paste0(n, "rate")), lon, lat, paste0("NPK:", n)))
  nc_close(nc)

  ncw <- nc_open(cg_f)
  lon_w <- ncvar_get(ncw, "lon")
  lat_w <- ncvar_get(ncw, "lat")
  area  <- orient_lonlat(ncvar_get(ncw, WEIGHT_VAR), lon_w, lat_w, WEIGHT_VAR)
  nc_close(ncw)

  if (!isTRUE(all.equal(lon, lon_w)) || !isTRUE(all.equal(lat, lat_w))) {
    stop("Grid mismatch between NPKGRIDS and CROPGRIDS for crop '", crop, "'")
  }

  # area-weighted aggregation per nutrient
  dbg_on <- Sys.getenv("AGG_DEBUG", "0") == "1"
  res <- vector("list", length(NUTRIENTS))
  names(res) <- NUTRIENTS
  for (k in seq_along(NUTRIENTS)) {
    res[[k]] <- aggregate_rate_area(rate_raw[[k]], area, AGG_FACTOR,
                                    debug = dbg_on && NUTRIENTS[k] == "N")
  }
  agg_area <- res[[1]]$area   # identical across nutrients (same area field)

  # output coordinates inherited from the input grid
  lon_out <- block_coord(lon, AGG_FACTOR)
  lat_out <- block_coord(lat, AGG_FACTOR)

  # canonicalize latitude to ascending, reordering every field consistently
  if (any(diff(lat_out) < 0)) {
    lat_out <- rev(lat_out)
    res <- lapply(res, function(r) {
      r$rate <- r$rate[, ncol(r$rate):1, drop = FALSE]
      r$area <- r$area[, ncol(r$area):1, drop = FALSE]
      r
    })
    agg_area <- agg_area[, ncol(agg_area):1, drop = FALSE]
  }

  # ------------------------------------------------------------------ write
  out_file <- file.path(OUT_DIR, paste0("NPKGRIDS_0p5deg_", crop, ".nc"))
  dim_lon <- ncdim_def("lon", "degrees_east", lon_out)
  dim_lat <- ncdim_def("lat", "degrees_north", lat_out)

  missval <- 1e+20
  ncv_rate <- lapply(NUTRIENTS, function(n) {
    ncvar_def(name = paste0(n, "rate"), units = paste0("kg-", n, "/ha"),
              dim = list(dim_lon, dim_lat), missval = missval, prec = "float",
              longname = paste(n, "application rate (area-weighted, 0.5 deg)"),
              compression = 9)
  })
  ncv_area <- ncvar_def(name = WEIGHT_VAR, units = "ha",
                        dim = list(dim_lon, dim_lat), missval = missval,
                        prec = "float",
                        longname = "harvested area summed over the 0.5 deg cell",
                        compression = 9)

  nc_out <- nc_create(out_file, c(ncv_rate, list(ncv_area)))
  for (k in seq_along(NUTRIENTS)) {
    ncvar_put(nc_out, ncv_rate[[k]], res[[k]]$rate)
  }
  ncvar_put(nc_out, ncv_area, agg_area)

  ncatt_put(nc_out, 0, "source",
            paste0("NPKGRIDS rates aggregated to 0.5 deg, weighted by CROPGRIDS ",
                   WEIGHT_VAR))
  ncatt_put(nc_out, 0, "aggregation",
            paste0("area-weighted mean over ", AGG_FACTOR, "x", AGG_FACTOR,
                   " native 0.05 deg cells"))
  ncatt_put(nc_out, 0, "creation_date", as.character(Sys.Date()))
  nc_close(nc_out)

  if (idx %% 10 == 0 || idx == length(crops)) {
    cat(sprintf("[%d/%d] %s\n", idx, length(crops), crop))
  }
}

cat("Done. Output written to", sQuote(OUT_DIR), "\n")
