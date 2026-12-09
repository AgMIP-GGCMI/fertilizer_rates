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
MASK_CACHE <- file.path(GAP_DIR, "country_mask_0p5deg.rds")  # shared with gapfill

COAST_COL <- "grey25"; COAST_LWD <- 0.5      # coastline
BORDER_COL <- "grey70"; BORDER_LWD <- 0.3    # country borders (thin, light)

dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

# ----------------------------------------------------------------------------
# Grid helpers (mirroring aggregate_npkgrids_0p5deg.R)
# ----------------------------------------------------------------------------
block_sum <- function(x, factor) {
  nlon <- nrow(x) / factor
  nlat <- ncol(x) / factor
  rowSums(aperm(array(x, dim = c(factor, nlon, factor, nlat)),
                c(2, 4, 1, 3)), dims = 2)
}
block_mean <- function(x, factor) {
  s <- block_sum(ifelse(is.finite(x), x, 0), factor)
  n <- block_sum(ifelse(is.finite(x), 1, 0), factor)   # keep matrix dims
  out <- s / n
  out[n <= 0] <- NA
  out
}
block_coord <- function(coord, factor) colMeans(matrix(coord, nrow = factor))

modal_country <- function(code, factor) {
  land <- is.finite(code) & code > 0
  codes <- sort(unique(as.vector(code[land])))
  nlon <- nrow(code) / factor
  nlat <- ncol(code) / factor
  best <- matrix(NA_real_, nrow = nlon, ncol = nlat)
  bestcnt <- matrix(0, nrow = nlon, ncol = nlat)
  for (k in codes) {
    cnt <- block_sum((code == k) & land, factor)
    upd <- cnt > bestcnt
    best[upd] <- k
    bestcnt[upd] <- cnt[upd]
  }
  best
}

# Nearest-index map target->source axis by value (lon wrap-aware, direction-safe).
nearest_axis <- function(target, source, wrap = FALSE, tol) {
  n <- length(source); ord <- order(source); s <- source[ord]
  if (wrap) {
    t2 <- target %% 360; s3 <- c(s - 360, s, s + 360)
    p <- pmin(pmax(findInterval(t2, s3), 1L), length(s3) - 1L)
    a <- s3[p]; b <- s3[p + 1L]
    useB <- abs(b - t2) <= abs(a - t2)
    dist <- ifelse(useB, abs(b - t2), abs(a - t2))
    idx <- ord[((ifelse(useB, p + 1L, p) - 1L) %% n) + 1L]
  } else {
    p <- pmin(pmax(findInterval(target, s), 1L), n - 1L)
    a <- s[p]; b <- s[p + 1L]
    useB <- abs(b - target) <= abs(a - target)
    dist <- ifelse(useB, abs(b - target), abs(a - target))
    idx <- ord[ifelse(useB, p + 1L, p)]
  }
  if (length(dist) && max(dist) > tol)
    stop(sprintf("coordinate alignment failed: max offset %.4g deg", max(dist)))
  idx
}

find_nc <- function(dir, prefix, crop) {
  f <- list.files(dir, pattern = paste0(prefix, crop, "[.]nc$"),
                  full.names = TRUE, recursive = TRUE)
  if (length(f) == 0) stop("no file for crop '", crop, "' under ", dir)
  f[1]
}
col_ramp <- colorRampPalette(c("#f7f7f7", "#d1e5f0", "#67a9cf", "#2166ac",
                               "#fddbc7", "#ef8a62", "#b2182b"))(100)
area_ramp <- colorRampPalette(c("#f7fbff", "#c6dbef", "#6baed6", "#2171b5",
                                "#08306b"))(100)
NA_COL <- "#cdeac0"           # light green: unpainted = missing (NA) cells
flag <- function(ok) ifelse(ok, "OK", "!")

# ----------------------------------------------------------------------------
# Map overlays: coastline (maps) + country borders (from the country mask)
# ----------------------------------------------------------------------------
get_country_mask <- function(lon05, lat05, factor) {
  if (file.exists(MASK_CACHE)) {
    m <- readRDS(MASK_CACHE)
    if (!is.null(attr(m, "lon")) &&
        isTRUE(all.equal(as.numeric(attr(m, "lon")), as.numeric(lon05))) &&
        isTRUE(all.equal(as.numeric(attr(m, "lat")), as.numeric(lat05))))
      return(m)
  }
  cf <- list.files(CROPGRIDS_DIR, pattern = "Countries_[0-9]+[.]nc$",
                   full.names = TRUE, recursive = TRUE)[1]
  if (is.na(cf)) return(NULL)
  nc <- nc_open(cf)
  cvar <- setdiff(names(nc$var), c("lon", "lat", "longitude", "latitude"))[1]
  clon <- ncvar_get(nc, "lon"); clat <- ncvar_get(nc, "lat")
  code <- ncvar_get(nc, cvar)
  nc_close(nc)
  cc <- modal_country(code, factor)
  clon05 <- block_coord(clon, factor); clat05 <- block_coord(clat, factor)
  li <- nearest_axis(lon05, clon05, wrap = TRUE, tol = 0.4)
  ai <- nearest_axis(lat05, clat05, wrap = FALSE, tol = 0.4)
  m <- cc[li, ai, drop = FALSE]
  attr(m, "lon") <- lon05; attr(m, "lat") <- lat05
  if (dir.create(dirname(MASK_CACHE), recursive = TRUE, showWarnings = FALSE) ||
      TRUE) try(saveRDS(m, MASK_CACHE), silent = TRUE)
  m
}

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
  npk <- nc_open(find_nc(NPKGRIDS_DIR, "NPKGRIDSv[0-9.]+_", crop))
  lon <- ncvar_get(npk, "lon"); lat <- ncvar_get(npk, "lat")
  nat <- ncvar_get(npk, paste0(NUTRIENT, "rate"))
  nat[nat < 0 | !is.finite(nat)] <- NA
  nc_close(npk)

  cwg <- nc_open(find_nc(CROPGRIDS_DIR, "CROPGRIDSv[0-9.]+_", crop))
  area <- ncvar_get(cwg, WEIGHT_VAR)
  croparea <- try(ncvar_get(cwg, "croparea"), silent = TRUE)
  nc_close(cwg)

  agg <- nc_open(file.path(AGG_DIR, paste0("NPKGRIDS_0p5deg_", crop, ".nc")))
  lon_a <- ncvar_get(agg, "lon"); lat_a <- ncvar_get(agg, "lat")
  ag <- ncvar_get(agg, paste0(NUTRIENT, "rate"))
  area_a <- ncvar_get(agg, WEIGHT_VAR)
  nc_close(agg)

  if (is.null(country_mask)) {
    country_mask <- get_country_mask(lon_a, lat_a, AGG_FACTOR <- nrow(nat) / length(lon_a))
  }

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
  ok <- area > 0 & is.finite(nat) & nat >= 0
  mass_nat <- sum((nat * area)[ok], na.rm = TRUE) / 1e6
  ok_a <- is.finite(ag) & is.finite(area_a)
  mass_agg <- sum((ag * area_a)[ok_a], na.rm = TRUE) / 1e6
  mdiff <- if (mass_nat > 0) 100 * (mass_agg - mass_nat) / mass_nat else 0
  oob_agg <- sum(ag < nr[1] - eps | ag > nr[2] + eps, na.rm = TRUE)
  grown <- sum(is.finite(ag) & is.finite(area_a) & area_a > 0)
  grown_na <- sum(is.na(ag) & is.finite(area_a) & area_a > 0)
  mean_aw <- if (sum(area[ok]) > 0) sum((nat * area)[ok]) / sum(area[ok]) else NA_real_
  # native N rates that the harvarea>0 gate drops (rate present, no harvested area)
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
    # grown cells that carry an own value or were omitted for low quality: with
    # every data-backed value kept, these two must account for all grown cells
    grown_cell <- is.finite(ag) & is.finite(area_a) & area_a > 0
    # grown cells omitted for low quality (self-fill-only cells, level 3)
    lvl3_grown <- sum(lvl == 3 & grown_cell, na.rm = TRUE)
    cover_na <- sum(is.na(gf) & land)
    i0 <- which(lvl == 0 & is.finite(ag) & is.finite(gf))
    preserved <- if (length(i0)) max(abs(gf[i0] - ag[i0])) else 0
    oob_gf <- sum(gf < nr[1] - eps | gf > nr[2] + eps, na.rm = TRUE)
    fill_pct <- if (nland > 0) 100 * (lvl1 + lvl2 + lvl3) / nland else 0
  }

  expl_agg <- strwrap(paste0(
    "Native 0.05deg ", NUTRIENT, " rates aggregated to 0.5deg as an ",
    "area-weighted mean (weights = CROPGRIDS harvested area) over each 0.5deg ",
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
          sprintf("lvl0 %d + lvl3grown %d / grown %d | max|lvl0-agg| %.3g (expected >0: lvl0 is data-backed-only mean)",
                  lvl0, lvl3_grown, grown, preserved),
          flag((lvl0 + lvl3_grown) == grown)),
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
    "Panels: A native rate, B harvested area used as the weight (log10 ha), ",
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
  area_d <- log10(1 + block_sum(area_pos, DISPLAY_FACTOR))  # display total harvested area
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
           paste0("B  CROPGRIDS harvested area (weight), log10 ha"), legend = TRUE)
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
