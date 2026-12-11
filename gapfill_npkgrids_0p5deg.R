# ============================================================================
# Gap-filling of the aggregated NPKGRIDS 0.5 deg fertilizer patterns
# ============================================================================
#
# Purpose:
#   Build the final per-crop 0.5 deg N application-rate field: an OWN value
#   wherever NPKGRIDS has data we trust, our own national/global fill
#   everywhere else on land. Ocean cells stay missing.
#
# Product logic, in two steps:
#   1. OMIT LOW QUALITY. An own value is the CROPGRIDS-area-weighted mean of
#      the DATA-BACKED native cells (Nset 1-9) of the 0.5 deg cell; a single
#      data-backed native cell is enough (no area minimum). Cells NPKGRIDS
#      gap-filled itself (Nset 10 NEIGHBOR, 11 CROPGROUP) are low quality and
#      never enter our values; a cell whose rate rests only on them is
#      omitted (gapfill_level 3). The native layers are read per crop here;
#      the aggregated file supplies grid, harvested area and reference.
#   2. GAPFILL. Every remaining cell without an own value gets the national
#      mean (level 1) or, where the country has no own data for the crop, the
#      global mean (level 2). Ocean stays NA.
#
# Every data-backed value NPKGRIDS reports therefore stands in this product.
# Rates that are LOW ENOUGH TO BE SUSPECT are identified by
# tools/identify_too_low.R and reported there, not omitted here: NPKGRIDS
# carries no information that separates a genuinely low-input population from
# an artefact of spatialized national statistics (its Nqual flag is an absolute,
# country-level deviation and has no direction), and the only replacement this
# pipeline could put in its place is a national or global average, which is
# wrong for that place by construction. Screens that only relocate a threshold
# cannot bound the area they condemn either, so a "rare outlier" reading of any
# such threshold is not available from these data.
#
# Gap-filling hierarchy (per crop):
#   level 0: own data-backed value (Nset 1-9 cells of that 0.5 deg cell)
#   level 1: national mean (cell was empty)
#   level 2: global mean (cell was empty; country-mask gap or no own data there)
#   level 3: omitted, low quality: cell rate was NPKGRIDS self-fill only
#            (Nset 10/11); value replaced by the level-1/2 fill
#   NA     : ocean / Antarctic cells not in the country mask
#
# Input:
#   - 0.5 deg per-crop aggregated nc (NPKGRIDS_0p5deg_<crop>.nc): Nrate and the
#     aggregated weight variable (WEIGHT_VAR, default harvarea).
#   - native NPKGRIDS (<NUT>rate/<NUT>set) + CROPGRIDS area files per crop
#     (data-backed cell means for the own values), all of the dataset version
#     the raw directory's data.json names.
#   - country mask (Countries_2018.nc): integer country codes, non-positive /
#     non-finite = ocean; resampled to 0.5 deg by modal country per 0.5 deg
#     cell (10x10 native cells).
#
# Output (per crop): NPKGRIDS_0p5deg_gapfilled_<crop>.nc with Nrate
#   (gap-filled), gapfill_level and the weight carried through under its own
#   WEIGHT_VAR name, plus gapfill_summary.rds for the final report. Only N is
#   processed; P2O5/K2O are out of scope for this product line.
# ============================================================================

library(ncdf4)

# ----------------------------------------------------------------------------
# Settings: shared pipeline configuration (paths, crops, screening thresholds)
# ----------------------------------------------------------------------------
# npkgrids_pipeline_settings.R is pure definitions + Sys.getenv(), so it
# is always read fresh: a long-lived R session can never work from stale
# settings variables.
.np_cfg <- "npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg)) .np_cfg <- "../npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg))
  stop("npkgrids_pipeline_settings.R not found - run from the repository root")
source(.np_cfg)

# Grid, mask and hand-off helpers come from npkgrids_common_functions.R, which
# the settings file sources.

dir.create(GAP_DIR, recursive = TRUE, showWarnings = FALSE)

# ----------------------------------------------------------------------------
# Native-layer statistics
# ----------------------------------------------------------------------------
# Per-crop input files of ONE dataset version (the one each directory's
# data.json names), resolved once: the rates and the areas of a crop cannot
# then come from different vintages.
npk_files <- npk_crop_files(NPKGRIDS_DIR, "NPKGRIDS", "NPKGRIDS")
cg_files  <- npk_crop_files(CROPGRIDS_DIR, "CROPGRIDS", "CROPGRIDS")

# Per-0.5deg-cell data-backed statistics for one crop, read from the
# native layers and aligned to lon_05/lat_05 by cell centre:
#   $db_rate  area-weighted mean over the data-backed (Nset 1-9) cells with
#             harvested area > 0 (NA where the cell has none) - this IS the
#             own value: NPKGRIDS' self-fills (Nset 10/11) are excluded, a
#             single data-backed cell suffices (no area minimum).
#   $db_area  summed harvested area of those cells [ha].
native_block_stats <- function(crop) {
  f_rate <- npk_file_for(npk_files, crop); f_area <- npk_file_for(cg_files, crop)
  if (is.null(f_rate) || is.null(f_area))
    stop(crop, ": no ", if (is.null(f_rate)) "NPKGRIDS" else "CROPGRIDS",
         " file of the pinned dataset version under ",
         if (is.null(f_rate)) NPKGRIDS_DIR else CROPGRIDS_DIR,
         " - the aggregated file is from a different version: rerun the download",
         " stage and aggregate_npkgrids_0p5deg.R")
  nc <- nc_open(f_rate)
  nlon <- ncvar_get(nc, "lon"); nlat <- ncvar_get(nc, "lat")
  rate <- orient_lonlat(ncvar_get(nc, paste0(NUTRIENT, "rate")), nlon, nlat,
                        paste0(crop, " ", NUTRIENT, "rate"))
  setv <- orient_lonlat(ncvar_get(nc, paste0(NUTRIENT, "set")), nlon, nlat,
                        paste0(crop, " ", NUTRIENT, "set"))
  nc_close(nc)
  ncw <- nc_open(f_area)
  alon <- ncvar_get(ncw, "lon"); alat <- ncvar_get(ncw, "lat")
  area <- orient_lonlat(ncvar_get(ncw, WEIGHT_VAR), alon, alat,
                        paste0(crop, " ", WEIGHT_VAR))
  nc_close(ncw)
  if (!isTRUE(all.equal(nlon, alon)) || !isTRUE(all.equal(nlat, alat)))
    stop("native grid mismatch NPKGRIDS vs CROPGRIDS for ", crop)

  dat <- is.finite(area) & area > 0 & is.finite(rate) & rate >= 0 &
    is.finite(setv) & setv >= 1 & setv <= 9         # data-backed source
  dbA  <- block_sum(ifelse(dat, area, 0), AGG_FACTOR)
  dbRA <- block_sum(ifelse(dat, rate * area, 0), AGG_FACTOR)
  db_rate <- ifelse(dbA > 0, dbRA / pmax(dbA, 1e-30), NA_real_)
  # 0.5 deg cell centres on the native grid -> aggregated grid (exact value match)
  li <- nearest_axis(lon_05, block_coord(nlon, AGG_FACTOR), wrap = TRUE)
  ai <- nearest_axis(lat_05, block_coord(nlat, AGG_FACTOR), wrap = FALSE)
  list(db_rate = db_rate[li, ai, drop = FALSE], db_area = dbA[li, ai, drop = FALSE])
}

# ----------------------------------------------------------------------------
# Reference grid and the 0.5 deg country + land mask
# ----------------------------------------------------------------------------
agg_files <- list.files(AGG_DIR, pattern = "^NPKGRIDS_0p5deg_[^.]+[.]nc$",
                        full.names = TRUE)
agg_files <- agg_files[!grepl("^NPKGRIDS_0p5deg_gapfilled_", basename(agg_files))]
if (!identical(CROPS, "all")) {
  want    <- if (identical(CROPS, "ggcmi")) GGCMI_CROPS else CROPS
  crop_of <- gsub("^NPKGRIDS_0p5deg_|[.]nc$", "", basename(agg_files))
  absent  <- setdiff(want, crop_of)
  if (length(absent))
    warning("no aggregated file for: ", paste(absent, collapse = ", "))
  agg_files <- agg_files[crop_of %in% want]
}
if (length(agg_files) == 0)
  stop("no aggregated NPKGRIDS_0p5deg_*.nc in ", AGG_DIR,
       " - run aggregate_npkgrids_0p5deg.R first")

# Reference 0.5 deg grid (coords) from one aggregated file.
ref <- nc_open(agg_files[1])
lon_05 <- ncvar_get(ref, "lon"); lat_05 <- ncvar_get(ref, "lat")
nc_close(ref)

# Modal country per 0.5 deg cell, from the CROPGRIDS Countries_<year>.nc file.
# npk_country_mask() owns the cache: it rebuilds when the grid or the mask file
# changed, and gap-fill is the stage that writes it.
country_05 <- npk_country_mask(lon_05, lat_05, AGG_FACTOR)
land <- is.finite(country_05)
stopifnot(all(dim(country_05) == c(length(lon_05), length(lat_05))))
message(sprintf("country mask: %d land cells, %d countries",
  sum(land), length(unique(country_05[land]))))
message("own values: data-backed (Nset 1-9) cell means; every data-backed",
        " value is kept (suspect low rates are reported, not omitted)")

# ----------------------------------------------------------------------------
# Gap-fill each crop (N only, one output file per crop)
# ----------------------------------------------------------------------------
# Per-crop fill statistics, persisted to GAPFILL_SUMMARY_FILE after the loop
# for the final report (tools/report_npkgrids_product.R).
gap_sum <- list()

for (idx in seq_along(agg_files)) {
  f <- agg_files[idx]
  crop <- sub("^NPKGRIDS_0p5deg_", "", sub("[.]nc$", "", basename(f)))

  nc <- npk_open(f, paste0("aggregated file (", crop, ")"))
  Nrate <- npk_get_var(nc, paste0(NUTRIENT, "rate"))
  area  <- npk_get_var(nc, WEIGHT_VAR)
  nc_close(nc)

  has_crop <- is.finite(area) & area > 0
  # Fill = land (country known or cropland) that has no own value.
  fill_land <- is.finite(country_05) | has_crop
  known <- is.finite(country_05)
  kf <- as.vector(ifelse(known, country_05, NA))    # group by country

  # ---- step 1: own (trusted, data-backed) values ------------------------------
  # Own value = CROPGRIDS-area-weighted mean of the cell's DATA-BACKED native
  # cells (Nset 1-9); NPKGRIDS' self-fills (10/11) never enter it, a single
  # data-backed cell suffices (no area minimum). Country/global means are
  # computed ONLY over these cells.
  nst   <- native_block_stats(crop)
  own   <- nst$db_rate
  valid <- has_crop & is.finite(own) & own >= 0
  # Cells where NPKGRIDS reported a rate that rests ONLY on its own
  # neighbour/crop-group fills: no data-backed cell -> omitted (level 3).
  omitted_lq <- has_crop & !valid & is.finite(Nrate)

  wv <- as.vector(ifelse(valid, own * area, NA))
  wf <- as.vector(ifelse(valid, area, NA))

  num <- tapply(wv, kf, sum, na.rm = TRUE)        # per country
  den <- tapply(wf, kf, sum, na.rm = TRUE)
  cmean <- num / den
  cmean[is.na(den) | den <= 0] <- NA
  # A country fills from its own data-backed cells whenever it has any; only a
  # country without own data for this crop falls through to the global mean.
  cc <- (!is.na(cmean))[as.character(country_05)]   # NA over ocean / mask gaps
  cc[is.na(cc)] <- FALSE
  own_ctry <- as.vector(cc)  # country has own data for this crop (per cell)
  knw      <- as.vector(known)
  # Every mask here is a PLAIN per-cell vector (length ncell): combining
  # matrix-shaped and vector-shaped masks with & depends on array recycling
  # and broke once with "non-conformable arrays", so shapes stay explicit.
  stopifnot(length(knw) == length(own_ctry))
  # crop area in a country the mask knows but that has no own data for this crop
  nodata_ctry <- knw & !own_ctry

  # Global fallback: area-weighted mean of every own value of this crop.
  gmean <- wmean(as.vector(own), as.vector(ifelse(valid, area, NA)))

  # ---- step 2: gap-fill -------------------------------------------------------
  out <- own
  out[omitted_lq] <- NA              # self-fill-only cells keep no own value
  lvl <- matrix(NA_real_, nrow = nrow(out), ncol = ncol(out))
  lvl[valid] <- 0                    # every data-backed value stands

  fillcells <- which(fill_land & is.na(out))
  if (length(fillcells) > 0 && !is.na(gmean)) {
    code <- country_05[fillcells]                 # NA where country mask has a gap
    cm <- cmean[as.character(code)]               # NA if country unknown or no data
    use_nat <- own_ctry[fillcells] & !is.na(cm)   # national mean only if own data
    vals <- ifelse(use_nat, cm, gmean)
    out[fillcells] <- vals
    lvl[fillcells[use_nat]] <- 1
    rest <- fillcells[!use_nat]
    lvl[rest] <- 2          # global mean: no mask country, or no own data there
  }
  # An omitted cell IS level 3 whether or not a fill value reached it: the level
  # records the decision taken for the cell, so level accounting adds up over
  # the cropped cells by construction, not by the accident of a working fill.
  lvl[omitted_lq] <- 3

  # ---- diagnostics -------------------------------------------------------
  l0cells <- !is.na(lvl) & lvl == 0
  maxOwn  <- if (any(l0cells)) max(out[l0cells], na.rm = TRUE) else NA_real_
  maxGf  <- suppressWarnings(max(out, na.rm = TRUE))
  nExceed <- if (is.finite(maxOwn)) sum(out > maxOwn + 1e-6, na.rm = TRUE) else 0L
  offMask <- sum(valid & !known)        # data cells the country mask missed
  remNA   <- sum(fill_land & is.na(out))            # should be 0 after fill
  nNoDataCoun <- length(unique(country_05[knw & !own_ctry]))
  nLQ  <- sum(lvl == 3, na.rm = TRUE)   # omitted: low quality
  diag <- sprintf("   ! %s maxOwn=%.1f maxGapfill=%.1f exceedMaxOwn=%d dataOffMask=%d globalStillNA=%d countriesWithoutOwnData=%d",
    crop, maxOwn, maxGf, nExceed, offMask, remNA, nNoDataCoun)
  if (nExceed > 0) diag <- paste(diag, "<<< BUG: fill exceeds max own value")
  cat(sprintf("[%d/%d] %s N | own=%d nat=%d glob=%d omit_lowqual=%d land=%d | gmean=%.2f\n",
    idx, length(agg_files), crop, sum(lvl == 0, na.rm = TRUE),
    sum(lvl == 1, na.rm = TRUE), sum(lvl == 2, na.rm = TRUE),
    nLQ, sum(land), gmean))
  cat(diag, "\n")
  # Lowest-intensity countries of this crop: they keep their own values here,
  # tools/identify_too_low.R decides which of them are suspect and the final
  # report names them.
  bs <- which(!is.na(cmean) & den >= 1e5)
  if (length(bs)) {
    bs <- bs[order(cmean[bs])][seq_len(min(12, length(bs)))]
    cat(sprintf("   - %s lowest-intensity crop countries: %s\n", crop,
      paste(sprintf("%s(mean %.1f, %.2gMha)", names(cmean)[bs],
                    cmean[bs], den[bs] / 1e6), collapse = " ")))
  }

  # ---- statistics for the final report ---------------------------------------
  per_lvl_country <- function(mask, what) {  # mask cells -> per-country vector
    if (!sum(mask)) return(setNames(numeric(0), character(0)))
    codes <- as.character(country_05[mask])
    if (what == "mha") tapply(area[mask], codes, sum, na.rm = TRUE) / 1e6 else
      tapply(area[mask], codes, length)
  }
  gap_sum[[crop]] <- list(
    level_cells = sapply(0:3, function(k) sum(lvl == k, na.rm = TRUE)),
    level_grown_mha = sapply(0:3, function(k)
      sum(area[!is.na(lvl) & lvl == k], na.rm = TRUE) / 1e6),
    land_cells = sum(land), crop_cells = sum(has_crop),
    global_mean = gmean,
    # low quality: cells whose rate was NPKGRIDS self-fill only, so the product
    # value there is the level-1/2 fill, not the cell's own rate
    lq_cells = per_lvl_country(omitted_lq, "cells"),
    lq_mha = per_lvl_country(omitted_lq, "mha"),
    # countries without usable crop data (their land gets the global mean)
    nodata_mha = per_lvl_country(as.vector(has_crop) & nodata_ctry, "mha")
  )


  # ---- write ----
  dim_lon <- ncdim_def("lon", "degrees_east", lon_05)
  dim_lat <- ncdim_def("lat", "degrees_north", lat_05)
  lvl_desc <- "value origin (0 own data-backed value (Nset 1-9), 1 national mean, 2 global mean, 3 omitted low quality (NPKGRIDS self-fill only))"
  vdef <- list(                            # unnamed list, as nc_create expects
    ncvar_def(paste0(NUTRIENT, "rate"), "kg-N/ha", list(dim_lon, dim_lat),
      missval = MISSVAL, prec = "float",
      longname = "N application rate (gap-filled, 0.5 deg)", compression = 9),
    ncvar_def("gapfill_level", "", list(dim_lon, dim_lat), missval = MISSVAL,
      prec = "float", longname = lvl_desc, compression = 9),
    ncvar_def(WEIGHT_VAR, "ha", list(dim_lon, dim_lat), missval = MISSVAL,
      prec = "float", longname = paste(WEIGHT_VAR, "(0.5 deg)"),
      compression = 9))

  out_file <- file.path(GAP_DIR, paste0("NPKGRIDS_0p5deg_gapfilled_", crop, ".nc"))
  nc_out <- nc_create(out_file, vdef)
  ncvar_put(nc_out, paste0(NUTRIENT, "rate"), out)   # put by variable NAME
  ncvar_put(nc_out, "gapfill_level", lvl)
  ncvar_put(nc_out, WEIGHT_VAR, area)
  ncatt_put(nc_out, 0, "source", "NPKGRIDS 0.5deg gap-filled (own values data-backed Nset 1-9 only; national->global fill)")
  ncatt_put(nc_out, 0, "reference_year", REFYEAR)
  ncatt_put(nc_out, 0, "creation_date", as.character(Sys.Date()))
  nc_close(nc_out)
}

npk_write_rds(gap_sum, GAPFILL_SUMMARY_FILE,
              extra = list(crops_ran = names(gap_sum),
                           mask_file = attr(country_05, "mask_file")))
cat("Per-crop fill statistics written to", sQuote(GAPFILL_SUMMARY_FILE), "\n")

cat("Gap-filled files written to", sQuote(GAP_DIR), "\n")
