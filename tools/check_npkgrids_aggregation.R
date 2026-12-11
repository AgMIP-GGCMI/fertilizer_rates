# ============================================================================
# Visual + numerical plausibility check for NPKGRIDS aggregation and gap-fill
# ============================================================================
#
# Companion to aggregate_npkgrids_0p5deg.R and gapfill_npkgrids_0p5deg.R.
# Per crop (PDF page 1): native 0.05deg | aggregated 0.5deg | gap-filled 0.5deg
# on a shared colour scale, with coastlines and (light-grey) administrative
# borders overlaid so value snapping to borders can be checked. PDF page 2 is a
# short markdown-style report of the plausibility checks.
#
# This is a development/inspection tool, not part of the production pipeline.
# ============================================================================

library(ncdf4)
library(fields)
library(maps)

# ----------------------------------------------------------------------------
# Settings: shared pipeline configuration (paths, crops, nutrient)
# ----------------------------------------------------------------------------
# npkgrids_pipeline_settings.R is pure definitions + Sys.getenv(), so it
# is always read fresh: a long-lived R session can never work from stale
# settings variables.
.np_cfg <- "npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg)) .np_cfg <- "../npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg))
  stop("npkgrids_pipeline_settings.R not found - run from the repository root")
source(.np_cfg)
# CROPS preset resolution specific to this tool: "all" = every aggregated file.
CROPS <- if (identical(CROPS, "ggcmi")) GGCMI_CROPS else
  if (identical(CROPS, "all"))
    gsub("^NPKGRIDS_0p5deg_|[.]nc$", "",
        list.files(AGG_DIR, "^NPKGRIDS_0p5deg_[^.]+[.]nc$")) else CROPS
DISPLAY_FACTOR <- 5      # block-mean native grid for plotting (0.05 -> 0.25 deg)

# Only crops that were actually aggregated: verifying a crop with no product
# file is not a finding, and one missing file should not stop the run.
have_agg <- file.exists(file.path(AGG_DIR, paste0("NPKGRIDS_0p5deg_", CROPS,
                                                  ".nc")))
missing  <- CROPS[!have_agg]
if (length(missing))
  warning("no aggregated file for: ", paste(missing, collapse = ", "),
          " - skipped (run aggregate_npkgrids_0p5deg.R)")
CROPS <- CROPS[have_agg]
if (!length(CROPS))
  stop("no aggregated NPKGRIDS_0p5deg_*.nc files in ", AGG_DIR, " to check")

COAST_COL <- "grey25"; COAST_LWD <- 0.5      # coastline
BORDER_COL <- "grey70"; BORDER_LWD <- 0.3    # country borders (thin, light)

dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

# Grid helpers come from npkgrids_common_functions.R (sourced by the settings).
# Native inputs are pinned to the version each raw directory's data.json names.
npk_files <- npk_crop_files(NPKGRIDS_DIR, "NPKGRIDS", "NPKGRIDS")
cg_files  <- npk_crop_files(CROPGRIDS_DIR, "CROPGRIDS", "CROPGRIDS")

col_ramp <- colorRampPalette(c("#f7f7f7", "#d1e5f0", "#67a9cf", "#2166ac",
                               "#fddbc7", "#ef8a62", "#b2182b"))(100)
area_ramp <- colorRampPalette(c("#f7fbff", "#c6dbef", "#6baed6", "#2171b5",
                                "#08306b"))(100)
NA_COL <- "#cdeac0"           # light green: unpainted = missing (NA) cells
flag <- function(ok) ifelse(ok, "OK", "!")

# ----------------------------------------------------------------------------
# Map overlays: coastline (maps) + country borders (from the country mask)
# ----------------------------------------------------------------------------
# Read-only use of the shared mask: gap-fill owns the cache, and a verification
# tool must not be able to leave a rebuilt mask behind for the product to use.
country_mask <- NULL
add_country_borders <- function(mask, lon, lat, col = BORDER_COL, lwd = BORDER_LWD) {
  dlon <- abs(lon[2] - lon[1]); dlat <- abs(lat[2] - lat[1])
  nr <- nrow(mask); nc <- ncol(mask)
  # neighbour differs only where both are land (interior borders; coasts from maps)
  A <- mask[-nr, , drop = FALSE]; B <- mask[-1L, , drop = FALSE]      # lon-adjacent
  dh <- !is.na(A) & !is.na(B) & (A != B)
  if (any(dh)) {
    ii <- which(dh, arr.ind = TRUE)
    xm <- lon[ii[, 1] + 1L] - dlon / 2
    segments(xm, lat[ii[, 2]] - dlat / 2, xm, lat[ii[, 2]] + dlat / 2,
             col = col, lwd = lwd)
  }
  A <- mask[, -nc, drop = FALSE]; B <- mask[, -1L, drop = FALSE]      # lat-adjacent
  dv <- !is.na(A) & !is.na(B) & (A != B)
  if (any(dv)) {
    jj <- which(dv, arr.ind = TRUE)
    ym <- lat[jj[, 2] + 1L] - dlat / 2
    segments(lon[jj[, 1]] - dlon / 2, ym, lon[jj[, 1]] + dlon / 2, ym,
             col = col, lwd = lwd)
  }
}

# ----------------------------------------------------------------------------
# Markdown-style report renderer (base graphics; no external packages)
# ----------------------------------------------------------------------------
draw_table <- function(x0, y, header, rows, cex = 0.85, line = 0.03,
                       pad = 0.018) {
  ncol <- length(header)
  all_rows <- c(list(header), rows)
  colw <- vapply(seq_len(ncol), function(cc)
    max(strwidth(vapply(all_rows, function(r) r[cc], character(1)), cex = cex)) + pad,
    numeric(1))
  x <- x0
  for (cc in seq_len(ncol)) {
    text(x, y, header[cc], adj = c(0, 0.5), cex = cex, font = 2); x <- x + colw[cc]
  }
  yr <- y - line * 0.6
  segments(x0, yr, x, yr, col = "grey40")           # header rule
  y <- y - line
  for (r in rows) {
    x <- x0
    for (cc in seq_len(ncol)) {
      col <- "black"
      if (cc == ncol) {
        # `else` must not open a line: R ends the statement at the newline
        col <- if (r[cc] == "OK") "#1a7f37" else
          if (r[cc] == "!") "#b6232a" else "black"
      }
      text(x, y, r[cc], adj = c(0, 0.5), cex = cex, col = col)
      x <- x + colw[cc]
    }
    y <- y - line
  }
  invisible(y)
}

draw_report <- function(blocks, x = 0.035, cex = 0.85, line = 0.03) {
  y <- 0.94
  for (b in blocks) {
    if (b$type == "h2") {
      text(x, y, b$text, adj = c(0, 0.5), cex = 1.02, font = 2, col = "grey10")
      y <- y - 0.042
    } else if (b$type == "body") {
      for (ln in b$text) {
        text(x, y, ln, adj = c(0, 0.5), cex = cex, col = "grey15"); y <- y - line
      }
      y <- y - 0.012
    } else if (b$type == "table") {
      y <- draw_table(x, y, b$header, b$rows, cex = cex, line = line) - 0.012
    }
  }
}

# ----------------------------------------------------------------------------
# Per-crop diagnostics + plot
# ----------------------------------------------------------------------------
country_mask <- NULL
for (crop in CROPS) {
  if (!(crop %in% names(npk_files)) || !(crop %in% names(cg_files))) {
    warning(crop, ": no native NPKGRIDS or CROPGRIDS file of the pinned ",
            "version - skipped"); next
  }
  npk <- nc_open(npk_files[[crop]])
  lon <- ncvar_get(npk, "lon"); lat <- ncvar_get(npk, "lat")
  nat <- orient_lonlat(ncvar_get(npk, paste0(NUTRIENT, "rate")), lon, lat,
                       paste0(crop, " native ", NUTRIENT, "rate"))
  nat[nat < 0 | !is.finite(nat)] <- NA
  nc_close(npk)

  cwg <- nc_open(cg_files[[crop]])
  clon <- ncvar_get(cwg, "lon"); clat <- ncvar_get(cwg, "lat")
  area <- orient_lonlat(ncvar_get(cwg, WEIGHT_VAR), clon, clat,
                        paste0(crop, " ", WEIGHT_VAR))
  croparea <- try(orient_lonlat(ncvar_get(cwg, "croparea"), clon, clat,
                               paste0(crop, " croparea")), silent = TRUE)
  nc_close(cwg)

  agg_file <- file.path(AGG_DIR, paste0("NPKGRIDS_0p5deg_", crop, ".nc"))
  agg <- nc_open(agg_file)
  lon_a <- ncvar_get(agg, "lon"); lat_a <- ncvar_get(agg, "lat")
  ag <- npk_get_var(agg, paste0(NUTRIENT, "rate"), agg_file)
  area_a <- npk_get_var(agg, WEIGHT_VAR, agg_file)
  nc_close(agg)

  # borders for the maps, from the shared mask build, on the PRODUCT grid and
  # with AGG_FACTOR - never inferred from an array whose orientation this tool
  # has not checked - and read-only: gap-fill owns that cache.
  if (is.null(country_mask))
    country_mask <- npk_country_mask(lon_a, lat_a, AGG_FACTOR,
                                     write_cache = FALSE, required = FALSE)

  gf_file <- file.path(GAP_DIR, paste0("NPKGRIDS_0p5deg_gapfilled_", crop, ".nc"))
  have_gf <- file.exists(gf_file)
  if (have_gf) {
    gnc <- nc_open(gf_file)
    gf <- ncvar_get(gnc, paste0(NUTRIENT, "rate"))
    lvl <- ncvar_get(gnc, "gapfill_level")
    nc_close(gnc)
  }

  nr <- range(nat, na.rm = TRUE); eps <- 1e-6

  # ---- aggregation checks ----
  # is.finite(area) matters: a fill value in the area field would otherwise make
  # `ok` NA there, area[ok] return an NA, and the if() below an NA condition.
  ok <- is.finite(area) & area > 0 & is.finite(nat) & nat >= 0
  mass_nat <- sum((nat * area)[ok], na.rm = TRUE) / 1e6
  ok_a <- is.finite(ag) & is.finite(area_a)
  mass_agg <- sum((ag * area_a)[ok_a], na.rm = TRUE) / 1e6
  mdiff <- if (mass_nat > 0) 100 * (mass_agg - mass_nat) / mass_nat else 0
  oob_agg <- sum(ag < nr[1] - eps | ag > nr[2] + eps, na.rm = TRUE)
  grown <- sum(is.finite(ag) & is.finite(area_a) & area_a > 0)
  grown_na <- sum(is.na(ag) & is.finite(area_a) & area_a > 0)
  mean_aw <- if (sum(area[ok]) > 0) sum((nat * area)[ok]) / sum(area[ok]) else NA_real_
  # native N rates that the WEIGHT_VAR > 0 gate drops (rate present, no area)
  dropped_pos <- sum(nat > 0 & (is.na(area) | area <= 0), na.rm = TRUE)
  # grown (0.5deg) cells that fall outside the country/land mask (alignment check)
  grown_offmask <- if (!is.null(country_mask))
    sum(is.finite(ag) & is.finite(area_a) & area_a > 0 & is.na(country_mask)) else NA_integer_
  # NPKGRIDS source gaps: cells where CROPGRIDS has crop area but NPKGRIDS has no rate
  src_gap <- "n/a"
  if (!inherits(croparea, "try-error")) {
    cropped <- is.finite(croparea) & croparea > 0
    nmissing <- is.na(nat)                          # NPKGRIDS -1/NA -> no rate
    gap_all <- sum(cropped & nmissing); tot_all <- sum(cropped)
    ilon <- which(lon >= 73 & lon <= 135); ilat <- which(lat >= 18 & lat <= 53)  # China
    cn <- cropped[ilon, ilat, drop = FALSE] & nmissing[ilon, ilat, drop = FALSE]
    cn_tot <- sum(cropped[ilon, ilat, drop = FALSE])
    src_gap <- sprintf("%d/%d (%.1f%%) ; China %d/%d (%.1f%%)",
      gap_all, tot_all, 100 * gap_all / max(tot_all, 1),
      sum(cn), cn_tot, 100 * sum(cn) / max(cn_tot, 1))
  }

  # ---- gap-fill checks ----
  if (have_gf) {
    land <- !is.na(lvl)
    lvl0 <- sum(lvl == 0, na.rm = TRUE); lvl1 <- sum(lvl == 1, na.rm = TRUE)
    lvl2 <- sum(lvl == 2, na.rm = TRUE); lvl3 <- sum(lvl == 3, na.rm = TRUE)
    nland <- sum(land)
    # "grown" here is a cropped cell that HAS an aggregated NPKGRIDS rate
    # (is.finite(ag) above), and the level records the decision taken for it: with
    # every data-backed value kept, such a cell is either level 0 (own value
    # stands) or level 3 (omitted, self-fill only) - so those two must account for
    # all of them, and a grown cell with any other level, or with no level at all,
    # means the accounting is broken. (A cropped cell with no aggregated rate at
    # all is not "grown" here: it holds a fill value, level 1 or 2.)
    grown_cell <- is.finite(ag) & is.finite(area_a) & area_a > 0
    # grown cells omitted for low quality (self-fill-only cells, level 3)
    lvl3_grown <- sum(lvl == 3 & grown_cell, na.rm = TRUE)
    cover_na <- sum(is.na(gf) & land)
    grown_nolevel <- sum(grown_cell & is.na(lvl), na.rm = TRUE)
    i0 <- which(lvl == 0 & is.finite(ag) & is.finite(gf))
    preserved <- if (length(i0)) max(abs(gf[i0] - ag[i0])) else 0
    oob_gf <- sum(gf < nr[1] - eps | gf > nr[2] + eps, na.rm = TRUE)
    fill_pct <- if (nland > 0) 100 * (lvl1 + lvl2 + lvl3) / nland else 0
  }

  expl_agg <- strwrap(paste0(
    "Native 0.05deg ", NUTRIENT, " rates aggregated to 0.5deg as an ",
    "area-weighted mean (weights = CROPGRIDS ", WEIGHT_VAR, ") over each 0.5deg ",
    "cell (10x10 native cells). A mean conserves mass and cannot exceed its ",
    "inputs."), width = 100)
  expl_gf <- strwrap(paste0(
    "Product logic in two steps: 1) OMIT LOW QUALITY - own values are the ",
    "area-weighted mean over each cell's DATA-BACKED native cells (Nset 1-9); ",
    "NPKGRIDS' self-fills (Nset 10/11) never enter a value, and a cell whose ",
    "rate rested only on them is omitted (level 3). 2) GAPFILL - everything ",
    "without an own value gets the national mean, or the global mean where the ",
    "country has no own data for the crop. Every data-backed value NPKGRIDS ",
    "reports is kept: low rates that look implausible cannot be shown to be ",
    "wrong from NPKGRIDS alone, and they are reported as suspect by ",
    "tools/identify_too_low.R instead of being replaced. gapfill_level: 0 own ",
    "data-backed value, 1 national mean, 2 global mean (cell was empty), ",
    "3 omitted low quality (self-fill-only cell); NA = ocean. Filled values are ",
    "means, so they stay within the native range by construction. Level-0 values ",
    "may differ from the aggregated (all-cells) means wherever a cell mixed ",
    "data-backed and self-filled cells - the gap-fill keeps the data-backed ",
    "part only."),
    width = 100)

  blocks <- list(
    list(type = "h2", text = "Aggregation   (0.05deg -> 0.5deg)"),
    list(type = "body", text = expl_agg),
    list(type = "table", header = c("check", "result", "status"), rows = list(
      c("mass (Mt)", sprintf("%.2f -> %.2f   (D%+.3f%%)", mass_nat, mass_agg, mdiff),
        flag(abs(mdiff) < 0.001)),
      c("within native range", sprintf("OOB %d   [%.1f, %.1f]", oob_agg, nr[1], nr[2]),
        flag(oob_agg == 0)),
      c("NA on grown cells", sprintf("%d of %d grown", grown_na, grown),
        flag(grown_na == 0)),
      c("N>0 dropped (no area)", sprintf("%d native cells", dropped_pos), ""),
      c("cropland w/o NPKGRIDS rate", src_gap, ""))),
    list(type = "h2", text = "Omit low quality + gap-fill")
  )
  if (have_gf) {
    blocks <- c(blocks, list(
      list(type = "body", text = expl_gf),
      list(type = "table", header = c("check", "result", "status"), rows = list(
        c("NA on filled land", sprintf("%d", cover_na), flag(cover_na == 0)),
        c("grown cells accounted",
          sprintf("lvl0 %d + lvl3grown %d / grown %d | no level %d | max|lvl0-agg| %.3g (expected >0: lvl0 is data-backed-only mean)",
                  lvl0, lvl3_grown, grown, grown_nolevel, preserved),
          flag((lvl0 + lvl3_grown) == grown && grown_nolevel == 0)),
        c("gap-filled within range", sprintf("OOB %d", oob_gf), flag(oob_gf == 0)),
        c("grown cells off land-mask", sprintf("%d", grown_offmask),
          flag(!is.na(grown_offmask) && grown_offmask == 0)),
        c("levels", sprintf("own %d, national %d, global %d, omitted low quality %d (%.1f%% land filled)",
                            lvl0, lvl1, lvl2, lvl3, fill_pct), "")))))
  } else {
    blocks <- c(blocks, list(list(type = "body",
      text = "Gap-filled output not found - run gapfill_npkgrids_0p5deg.R.")))
  }
  blocks <- c(blocks, list(list(type = "body", text = strwrap(paste0(
    "Panels: A native rate, B the ", WEIGHT_VAR, " area used as the weight ",
    "(log10 ha), ",
    "C area-weighted aggregation, D gap-fill.  LIGHT GREEN = missing (NA), ",
    "distinct from a true zero rate (lowest colour band).  Dark thin lines are ",
    "coastlines; light grey is the 0.5deg country mask the gap-fill snapped to.  ",
    "OK = pass, ! = fail.  Grown-area mean ", NUTRIENT,
    " rate = ", sprintf("%.1f", mean_aw), " kg/ha."),
    width = 100))))

  # ---- PDF: page 1 maps (2x2), page 2 report ----
  pdf(file.path(PLOT_DIR, paste0("npk_", crop, ".pdf")), width = 16, height = 8.5)
  par(mfrow = c(2, 2), mar = c(3, 3, 3, 4))

  lon_d <- block_coord(lon, DISPLAY_FACTOR)
  lat_d <- block_coord(lat, DISPLAY_FACTOR)
  nat_d <- block_mean(nat, DISPLAY_FACTOR)          # display-downsampled rate
  area_pos <- ifelse(is.finite(area) & area > 0, area, 0)  # drop ocean/negative fill
  area_d <- log10(1 + block_sum(area_pos, DISPLAY_FACTOR))  # display total weight
  rate_zlim <- {
    cc <- c(nat_d[is.finite(nat_d)], ag[is.finite(ag)],
            if (have_gf) gf[is.finite(gf)])
    if (length(cc)) suppressWarnings(quantile(cc, c(0.01, 0.99), na.rm = TRUE)) else c(0, 1)
  }
  if (!all(is.finite(rate_zlim))) rate_zlim <- c(0, 1)
  area_zlim <- range(area_d[is.finite(area_d)], na.rm = TRUE)
  if (!all(is.finite(area_zlim)) || diff(area_zlim) == 0) area_zlim <- c(0, 1)

  draw_map <- function(lonv, latv, z, zlim, col, main, legend = TRUE) {
    plot.new()
    plot.window(xlim = range(lonv, na.rm = TRUE), ylim = c(-60, 84))
    rect(par("usr")[1], par("usr")[3], par("usr")[2], par("usr")[4],
         col = NA_COL, border = NA)                 # only true NA cells stay green
    # clamp finite values into the colour scale so image.plot colours every
    # non-NA cell; otherwise cells outside zlim are left blank and read as NA.
    zc <- ifelse(is.na(z), NA_real_, pmin(pmax(z, zlim[1]), zlim[2]))
    suppressWarnings(fields::image.plot(lonv, latv, zc, zlim = zlim, col = col,
                                        add = TRUE, addLegend = legend,
                                        legend.width = 1.2, legend.mar = 3))
    box(); axis(1); axis(2)
    title(main = main, line = 2.2); mtext("lon", 1, 2); mtext("lat", 2, 2.2)
    maps::map("world", add = TRUE, interior = FALSE, col = COAST_COL, lwd = COAST_LWD)
    if (!is.null(country_mask)) add_country_borders(country_mask, lon_a, lat_a)
  }

  draw_map(lon_d, lat_d, nat_d, rate_zlim, col_ramp,
           paste0("A  native ", NUTRIENT, " rate 0.05deg  (", crop, ")"), legend = FALSE)
  draw_map(lon_d, lat_d, area_d, area_zlim, area_ramp,
           paste0("B  CROPGRIDS ", WEIGHT_VAR, " (weight), log10 ha"), legend = TRUE)
  draw_map(lon_a, lat_a, ag, rate_zlim, col_ramp,
           paste0("C  aggregated ", NUTRIENT, " 0.5deg (area-weighted mean)"), legend = FALSE)
  if (have_gf) {
    draw_map(lon_a, lat_a, gf, rate_zlim, col_ramp,
             paste0("D  gap-filled ", NUTRIENT, " 0.5deg (national->global)"), legend = TRUE)
  } else {
    plot.new(); plot.window(c(0, 1), c(0, 1))
    title(main = "D  gap-filled  (not found)")
    text(0.5, 0.5, "run gapfill_npkgrids_0p5deg.R", cex = 1.2, col = "grey40")
  }

  # page 2
  par(mfrow = c(1, 1), mar = c(2, 2, 2, 1))
  plot.new(); plot.window(xlim = c(0, 1), ylim = c(0, 1))
  title(main = paste("Report -", crop, "(", NUTRIENT, ")"), cex.main = 1.3)
  draw_report(blocks)
  dev.off()

  cat(sprintf("[%d/%d] %s -> %s\n", which(CROPS == crop), length(CROPS), crop,
              file.path(PLOT_DIR, paste0("npk_", crop, ".pdf"))))
  cat(sprintf("     cropland w/o NPKGRIDS rate  %s : %s\n", NUTRIENT, src_gap))
}

cat("Plots in", sQuote(PLOT_DIR), "\n")
