# ============================================================================
# Final product report for the NPKGRIDS -> GGCMI phase-4 N pipeline
# ============================================================================
# Assembles the pipeline evidence into one report per product:
#   - quality assessment overview   (quality_summary.rds, written by
#                                    tools/identify_too_low.R)
#   - suspect low-rate populations  (suspects.rds, same stage; REPORTED here,
#                                    the products keep those values)
#   - gap-fill reason per crop      (gapfill_summary.rds, written by
#                                    gapfill_npkgrids_0p5deg.R, and the
#                                    gapfill_level variable in the products)
#   - final gap-filled product vs the original aggregated product
#                                    (the NPKGRIDS_0p5deg_*.nc pair in
#                                    AGG_DIR / GAP_DIR)
# Outputs (REPORT_DIR):
#   NPKGRIDS_phase4_report.pdf   overview text; quality + suspect table and
#                                per-crop suspect justifications (after the
#                                charts page); per-crop pages (maps, gap-fill
#                                reasons, suspect and omitted countries)
#   level_accounting.csv         cells and grown area per gapfill level x crop
#   quality_overview.csv         per-crop quality metrics, suspect thresholds,
#                                rationale
# Missing stage summaries degrade gracefully (sections are skipped with a
# note in the PDF); the level statistics always come from the product files.
#
# Run (outside the sandbox, from the repository root):
#   source("tools/report_npkgrids_product.R")
# ============================================================================

# npkgrids_pipeline_settings.R is pure definitions + Sys.getenv(), so it
# is always read fresh: a long-lived R session can never work from stale
# settings variables.
.np_cfg <- "npkgrids_pipeline_settings.R"
if (!exists(".np_cfg") || !file.exists(.np_cfg)) .np_cfg <- "../npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg))
  stop("npkgrids_pipeline_settings.R not found - run from the repository root")
source(.np_cfg)
.np_names <- "tools/country_names.R"
if (!file.exists(.np_names)) .np_names <- "country_names.R"
if (!file.exists(.np_names))
  stop("tools/country_names.R not found - run from the repository root")
source(.np_names)
suppressMessages(library(ncdf4))

dir.create(REPORT_DIR, recursive = TRUE, showWarnings = FALSE)

# ---- inputs ------------------------------------------------------------------
gf_files <- list.files(GAP_DIR, "^NPKGRIDS_0p5deg_gapfilled_[^.]+[.]nc$",
                       full.names = TRUE)
gf_crops <- gsub("^NPKGRIDS_0p5deg_gapfilled_|[.]nc$", "", basename(gf_files))
crops <- if (identical(CROPS, "all")) sort(gf_crops) else
  if (identical(CROPS, "ggcmi")) intersect(GGCMI_CROPS, gf_crops) else
    intersect(CROPS, gf_crops)
crops <- crops[vapply(crops, function(cr)
  file.exists(file.path(GAP_DIR, paste0("NPKGRIDS_0p5deg_gapfilled_", cr, ".nc"))),
  logical(1))]
if (!length(crops))
  stop("no gap-filled products in ", GAP_DIR, " - run gapfill_npkgrids_0p5deg.R")
missing_gf <- setdiff(CROPS, crops)
if (length(missing_gf) && !any(CROPS %in% c("all", "ggcmi")))
  warning("no gap-filled product for: ", paste(missing_gf, collapse = ", "))

qual <- if (file.exists(QUALITY_SUMMARY_FILE)) readRDS(QUALITY_SUMMARY_FILE) else {
  warning(QUALITY_SUMMARY_FILE, " missing - run tools/identify_too_low.R to ",
          "include the quality assessment in the report"); NULL}
sus <- if (file.exists(SUSPECT_FILE)) readRDS(SUSPECT_FILE) else {
  warning(SUSPECT_FILE, " missing - run tools/identify_too_low.R to include the",
          " suspect low-rate populations in the report"); NULL}
gsum <- if (file.exists(GAPFILL_SUMMARY_FILE)) readRDS(GAPFILL_SUMMARY_FILE) else {
  warning(GAPFILL_SUMMARY_FILE, " missing - fill-reason countries unavailable"); NULL}

# country code -> name: the list the mask file carries, cached in GAP_DIR
# (tools/country_names.R); cells are labelled "country <code>" without it
CTRY <- country_code_map()
cname <- function(code) {
  code <- as.character(code)
  nm <- CTRY[code]
  if (is.na(nm) || !nzchar(nm)) paste0("country ", code) else nm
}

# the rationale the low-population test wrote for this crop (suspects.rds)
pnote <- function(cr) {
  if (is.null(sus) || !(cr %in% names(sus))) return(NA_character_)
  n <- sus[[cr]]$note
  if (is.null(n) || length(n) != 1) NA_character_ else n
}
# the country table of the named population (NULL when nothing was named)
psus <- function(cr) {
  if (is.null(sus) || !(cr %in% names(sus))) return(NULL)
  sus[[cr]]$countries
}

# ---- shared drawing helpers (same style as the check tool) -------------------
COAST_COL <- "grey25"; COAST_LWD <- 0.5
NA_COL <- "#cdeac0"                                  # green = no value
col_ramp <- colorRampPalette(c("#f7f7f7", "#d1e5f0", "#67a9cf", "#2166ac",
                               "#053061"))(100)
diff_ramp <- colorRampPalette(c("#053061", "#2166ac", "#67a9cf", "#d1e5f0",
                                "#f7f7f7", "#f4a582", "#d6604d", "#b2182b",
                                "#67001f"))(100)   # negative -> positive
LEV_LAB <- c("0 own data-backed value",
             "1 national mean (was empty)",
             "2 global mean (was empty)",
             "3 omitted: low quality")
LEV_COL <- c("#4d9221", "#4393c3", "#92c5de", "#7570b3")
names(LEV_COL) <- as.character(0:3)

draw_map <- function(lonv, latv, z, zlim, col, main, breaks = NULL,
                     levels = FALSE) {
  plot.new()
  plot.window(xlim = range(lonv, na.rm = TRUE), ylim = c(-60, 84))
  rect(par("usr")[1], par("usr")[3], par("usr")[2], par("usr")[4],
       col = NA_COL, border = NA)
  if (levels) {
    zc <- matrix(as.numeric(z), nrow = nrow(z), ncol = ncol(z))
    suppressWarnings(fields::image.plot(lonv, latv, zc, breaks = breaks,
      col = LEV_COL, add = TRUE, addLegend = FALSE))
    legend("bottomleft", legend = LEV_LAB, fill = LEV_COL,
           cex = 0.6, bty = "n")
  } else {
    zc <- ifelse(is.na(z), NA_real_, pmin(pmax(z, zlim[1]), zlim[2]))
    suppressWarnings(fields::image.plot(lonv, latv, zc, zlim = zlim, col = col,
      add = TRUE, addLegend = TRUE, legend.width = 1.2, legend.mar = 3))
  }
  box(); axis(1); axis(2)
  title(main = main, line = 2.2); mtext("lon", 1, 2); mtext("lat", 2, 2.2)
  maps::map("world", add = TRUE, interior = FALSE, col = COAST_COL,
            lwd = COAST_LWD)
}

text_page <- function(lines, main) {         # sans-serif text, continues pages
  # Lines are drawn top-down; content that does not fit continues on a new
  # page, so a long section can never be silently truncated.
  y0 <- 0.95; dy <- 0.0225; ymin <- 0.02
  per <- max(1L, floor((y0 - ymin) / dy) + 1L)
  pages <- split(seq_along(lines), (seq_along(lines) - 1) %/% per)
  for (p in seq_along(pages)) {
    ls <- lines[pages[[p]]]
    par(mfrow = c(1, 1), mar = c(2, 2, 3, 1))
    plot.new(); plot.window(xlim = c(0, 1), ylim = c(0, 1))
    title(main = if (length(pages) == 1) main
                 else sprintf("%s (page %d of %d)", main, p, length(pages)),
          cex.main = 1.35)
    text(0.02, y0 - dy * (seq_along(ls) - 1), labels = ls, adj = c(0, 1),
         family = "sans", cex = 0.95)
  }
  invisible(length(pages))
}

draw_table <- function(header, rows, x, main, cex = 1) {
  # One left-aligned table; x = fraction position of each column. `main` may be
  # a character vector - the top margin grows with the number of title lines so
  # long headings are never clipped (R does not wrap plot titles).
  nt <- length(main)
  par(mfrow = c(1, 1), mar = c(2, 2, 2 + 1.4 * nt, 1))
  plot.new(); plot.window(xlim = c(0, 1), ylim = c(0, 1))
  title(main = main, cex.main = if (nt > 1) 1.15 else 1.35)
  y <- 0.92; dy <- min(0.045, 0.86 / (length(rows) + 2))
  text(x, rep(y, length(header)), header, adj = 0, font = 2, cex = cex)
  y <- y - dy * 0.6; segments(0.02, y, 0.985, y)
  y <- y - dy * 0.65
  for (r in rows) {
    text(x, rep(y, length(r)), as.character(r), adj = 0, cex = cex)
    y <- y - dy
  }
}

fmt <- function(v, f = "%.1f")                    # one-value -> display string
  if (length(v) != 1 || is.na(v) || !is.finite(v)) "n/a" else sprintf(f, v)
fmtthr <- function(v)                      # suspect threshold -> display string
  if (length(v) != 1 || is.na(v)) "n/a" else if (v > 0) sprintf("%g", v) else "none"
# Mha, but never rounded away to 0.00 - small countries are shown in kha
fmha <- function(v) {
  if (length(v) != 1 || is.na(v)) return("n/a")
  if (v >= 0.01) sprintf("%.2f Mha", v) else sprintf("%.0f kha", 1000 * v)
}

awq <- function(x, w, probs) {                     # area-weighted quantiles
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- (cumsum(w) - 0.5 * w) / sum(w)
  approx(cw, x, xout = probs, rule = 2)$y
}

# ---- per-crop data and statistics --------------------------------------------
acc <- list(); qov <- list()                        # CSV accumulators
per_crop <- list()
for (crop in crops) {
  fgf <- file.path(GAP_DIR, paste0("NPKGRIDS_0p5deg_gapfilled_", crop, ".nc"))
  fag <- file.path(AGG_DIR,  paste0("NPKGRIDS_0p5deg_", crop, ".nc"))
  nc <- nc_open(fgf)
  lon <- ncvar_get(nc, "lon"); lat <- ncvar_get(nc, "lat")
  gf <- ncvar_get(nc, paste0(NUTRIENT, "rate"))
  lvl <- ncvar_get(nc, "gapfill_level")
  area <- ncvar_get(nc, "harvarea")
  nc_close(nc)
  orig <- NULL
  if (file.exists(fag)) {
    nc <- nc_open(fag)
    orig <- ncvar_get(nc, paste0(NUTRIENT, "rate"))
    nc_close(nc)
  } else warning(crop, ": aggregated (original) file not found in ", AGG_DIR)

  grown <- is.finite(area) & area > 0
  own <- if (is.null(orig)) matrix(FALSE, nrow(grown), ncol(grown)) else
    grown & is.finite(orig)                # original product extent
  lv <- as.integer(lvl)                              # NA stays NA

  # cells per level: tabulate counts value i in element i, so lv+1 (levels
  # 1..4) must be read from element 1 - reading [2:5] shifts every level by one
  ncells <- tabulate(lv + 1L, nbins = 4L)          # NA (ocean) is not counted
  names(ncells) <- as.character(0:3)
  # every land cell belongs to exactly one level; catches a shifted/partial count
  stopifnot(sum(ncells) == sum(!is.na(lv)))
  grown_mha <- sapply(0:3, function(k)
    sum(area[!is.na(lv) & lv == k], na.rm = TRUE) / 1e6)
  acc[[crop]] <- c(setNames(ncells, paste0("cells_l", 0:3)),
                   setNames(grown_mha, paste0("grown_mha_l", 0:3)),
                   land_cells = sum(is.finite(lvl)),
                   grown_cells = sum(grown))

  st <- list(crop = crop, gf = gf, orig = orig, area = area, lvl = lvl,
             grown = grown, own = own, lon = lon, lat = lat,
             cells = ncells, gmha = grown_mha)
  if (any(grown) && any(own)) {
    aw_o <- function(x) sum((x * area)[own], na.rm = TRUE) / sum(area[own])
    q_o <- awq(orig[own], area[own], c(.05, .5, .95))
    q_f <- awq(gf[own], area[own], c(.05, .5, .95))
    st$stats <- data.frame(
      metric = c("area-weighted mean [kg N/ha]", "p5", "p50", "p95", "max",
                 paste0("total ", NUTRIENT, " [Tg]"), "cells with a value"),
      original = c(aw_o(orig), q_o, suppressWarnings(max(orig[own], na.rm = TRUE)),
                   # rate [kg/ha] x area [ha] = kg; 1 Tg = 1e9 kg
                   sum((orig * area)[own], na.rm = TRUE) / 1e9, sum(own)),
      final    = c(aw_o(gf), q_f, suppressWarnings(max(gf[own], na.rm = TRUE)),
                   sum((gf * area)[own], na.rm = TRUE) / 1e9, sum(is.finite(gf))))
  }
  per_crop[[crop]] <- st

  q <- if (!is.null(qual) && crop %in% names(qual)) qual[[crop]] else NULL
  s <- if (!is.null(sus) && crop %in% names(sus)) sus[[crop]] else NULL
  qov[[crop]] <- c(
    crop_area_mha   = if (!is.null(q)) q$crop_area_mha else NA,
    pct_data_backed = if (!is.null(q)) 100 * q$share_data else NA,
    pct_npk_filled  = if (!is.null(q)) 100 * q$share_filled else NA,
    mean_Nqual      = if (!is.null(q)) q$qual_mean else NA,
    tail_pct_below5 = if (!is.null(q)) q$tail_pct else NA,
    # low-population test: the crop's own area-weighted log-rate quartiles and
    # the fence they give, the share below the edge the gap test found, and how
    # much of the product sits under that edge. Reported, never applied.
    pile_pct_below    = if (!is.null(s)) s$pile_pct else NA,
    q1_data           = if (!is.null(s)) s$q1 else NA,
    q3_data           = if (!is.null(s)) s$q3 else NA,
    lower_fence       = if (!is.null(s)) s$fence else NA,
    suspect_threshold = if (!is.null(s)) s$threshold else NA,
    product_below_mha = if (!is.null(s)) s$product_below_mha else NA,
    product_below_pct = if (!is.null(s)) s$product_below_pct else NA
  )
}

# ---- CSV outputs ---------------------------------------------------------------
acc_df <- cbind(crop = names(acc),
                as.data.frame(do.call(rbind, acc), row.names = NULL))
write.csv(acc_df, file.path(REPORT_DIR, "level_accounting.csv"), row.names = FALSE)
qov_df <- cbind(crop = names(qov),
                as.data.frame(do.call(rbind, qov), row.names = NULL))
# the rationale the low-population test produced for that crop (or for naming
# nothing) - the only justification a suspect threshold has
qov_df$suspect_rationale <- vapply(names(qov), function(cr)
  { n <- pnote(cr); if (is.na(n)) "" else n }, character(1))
write.csv(qov_df, file.path(REPORT_DIR, "quality_overview.csv"), row.names = FALSE)

# ---- PDF -----------------------------------------------------------------------
pdf_file <- file.path(REPORT_DIR, "NPKGRIDS_phase4_report.pdf")
# onefile = TRUE must be given explicitly: cairo_pdf() defaults to one file per
# page, and with a fixed file name that means every page overwrites the last.
if (capabilities("cairo"))                       # sans-serif fonts render well
  cairo_pdf(pdf_file, width = 16, height = 8.5, onefile = TRUE) else
  pdf(pdf_file, width = 16, height = 8.5, onefile = TRUE)

# -- page 1: overview text
lines <- c(
  sprintf("NPKGRIDS gap-filled 0.5deg N fertilizer product - %d crops, reference year %s",
          length(crops), REFYEAR),
  sprintf("Generated %s by tools/report_npkgrids_product.R", Sys.Date()),
  "",
  "Pipeline: download -> aggregate 0.5deg -> omit low quality -> gap-fill",
  "(gapfill_level 0-3) -> this report. Suspect low rates are identified by",
  "tools/identify_too_low.R and reported here; they change no product value.",
  "",
  "Own values = area-weighted means of the data-backed native cells (Nset 1-9)",
  "only; NPKGRIDS self-fills (Nset 10/11) are omitted as low quality",
  "(gapfill_level 3). Every data-backed value NPKGRIDS reports stands in this",
  "product: a country whose rates are low cannot be shown to be wrong from",
  "NPKGRIDS alone (its Nqual flag is an absolute, country-level deviation from",
  "FAOSTAT/IFASTAT and has no direction), and the only substitute available",
  "here is a national or global mean, which is wrong wherever it is put. Low",
  "populations are therefore named and sized, not discarded.",
  "",
  "Quality metrics and the per-crop suspect thresholds are tabulated on the two",
  "pages after the charts page; every threshold comes from the crop's own",
  "distribution test, none is set by hand.",
  "",
  "Gap-fill levels: 0 own data-backed value | 1 national mean (was empty) |",
  "2 global mean (was empty, or the country has no own data for the crop) |",
  "3 omitted low quality (NPKGRIDS self-fill only).")
text_page(lines, "NPKGRIDS phase-4 N product - final report")

# -- page 2: quality + reason bar charts
par(mfrow = c(1, 2), mar = c(6, 4, 3, 1))
if (!is.null(qual)) {
  dat <- sapply(qov[crops], `[[`, "pct_data_backed")
  barplot(rbind(dat, 100 - dat), names.arg = crops, las = 2,
          col = c("#2166ac", "#f4a582"),
          main = "native crop area by Nset quality [%]", ylab = "% of crop area",
          ylim = c(0, 100))
  legend("topright", legend = c("data-backed (Nset 1-9)", "NPKGRIDS self-fill (10/11)"),
         fill = c("#2166ac", "#f4a582"), cex = 0.8, bty = "n")
} else plot.new()
share <- t(sapply(crops, function(cr) {
  v <- acc[[cr]][paste0("grown_mha_l", 0:3)]
  if (sum(v) == 0) rep(0, 4) else 100 * v / sum(v)
}))
barplot(t(share), names.arg = crops, las = 2, col = LEV_COL,
        main = "grown area by gap-fill reason [%]", ylab = "% of grown area")
legend("topright", legend = LEV_LAB, fill = LEV_COL, cex = 0.7, bty = "n")

# -- pages: quality + suspect status table, then suspects and their reasons
if (!is.null(qual)) {
  qtab <- lapply(names(qov), function(cr) c(
    cr,
    fmt(qov[[cr]][["crop_area_mha"]]),
    fmt(qov[[cr]][["pct_data_backed"]]),
    fmt(qov[[cr]][["mean_Nqual"]], "%.2f"),
    fmt(qov[[cr]][["tail_pct_below5"]], "%.1f"),
    fmt(qov[[cr]][["pile_pct_below"]], "%.1f"),
    fmt(qov[[cr]][["q1_data"]]),
    fmt(qov[[cr]][["lower_fence"]]),
    fmtthr(qov[[cr]][["suspect_threshold"]]),
    fmt(qov[[cr]][["product_below_mha"]], "%.1f")))
  draw_table(
    c("crop", "area [Mha]", "data [%]", "Nqual",
      sprintf("below %g [%%]", SUSPECT_TAIL_RATE), "named pile [%]", "Q1",
      sprintf("fence(Q1-%gIQR)", SUSPECT_FENCE_K), "suspect", "under [Mha]"),
    qtab,
    x = c(0.015, 0.10, 0.19, 0.25, 0.315, 0.42, 0.545, 0.645, 0.775, 0.855),
    cex = 0.9,
    main = c("Quality metrics and the low-population test: separated + extreme",
             sprintf("'data' = share from the crop's own sources; 'below %g' = area under" ,
                     SUSPECT_TAIL_RATE),
             "that many kg N/ha (descriptive); 'named pile' = area under the edge",
             sprintf("the gap test found; 'fence' = Q1 minus %g x IQR of the log rates." ,
                     SUSPECT_FENCE_K),
             "'suspect' = threshold named for that crop ('none' = no population passed",
             "both tests); 'under [Mha]' = product area below it. All of it is",
             "reported only - those values are kept in the product; reasons follow."))
} else {
  text_page("quality_summary.rds not found - run tools/identify_too_low.R",
            "Quality metrics and suspect thresholds")
}

fl_head <- c(
  "WHAT A SUSPECT THRESHOLD IS: the lower boundary of a low population this",
  "pipeline would not vouch for. tools/identify_too_low.R names such a",
  "population, from the crop's own data-backed rates, only if it is both",
  "  separated - the binned rates show a low pile, then",
  sprintf("  %g kg N/ha of near-empty bins, then the main distribution;",
          SUSPECT_GAP_BIN * SUSPECT_GAP_BINS),
  sprintf("  extreme - that edge lies below Q1 minus %g x the IQR of the",
          SUSPECT_FENCE_K),
  "  area-weighted log rates, the crop's own lower fence.",
  "A valley alone only proves that a second population exists; a pile reaching",
  "up to the fence is real low-input management, however separated, and is not",
  "named. Neither test bounds how much area a named population holds - a",
  "threshold fixes a position, not a mass - so the share it covers is printed",
  "as a measurement instead of being held to an assumed outlier rate.",
  "NOTHING HERE CHANGES THE PRODUCT. The values under a threshold are kept,",
  "because neither NPKGRIDS nor this test can tell a low-input population from",
  "an artefact of spatialized national statistics (Nqual is an absolute,",
  "country-level deviation without a direction), and replacing them with a",
  "national or global mean would put a demonstrably wrong rate on exactly that",
  "land. A country's total fertilizer N (FAOSTAT RFN, IFASTAT) could decide the",
  "direction; this pipeline does not fetch it. Every threshold below is an",
  "outcome of the test on the crop's own data, none is set by hand.",
  "")
fl_block <- function(cr) {
  thr <- qov[[cr]][["suspect_threshold"]]
  n   <- pnote(cr)
  bm  <- qov[[cr]][["product_below_mha"]]
  bp  <- qov[[cr]][["product_below_pct"]]
  ct  <- psus(cr)
  why <- if (is.na(n)) "(no rationale recorded - rerun tools/identify_too_low.R)" else
    n
  out <- c(sprintf("%s:", cr), paste0("   ", strwrap(
    if (!is.na(thr) && thr > 0) sprintf("suspect threshold %g kg N/ha - %s",
                                        thr, why)
    else sprintf("no suspect threshold - %s", why), width = 138)))
  if (!is.na(thr) && thr > 0) {
    out <- c(out, paste0("   ", strwrap(sprintf(paste(
      "These values are KEPT in the product. The area under the threshold is",
      "%s Mha (%s of the grown area), and a national or global mean would be",
      "wrong there, so this list is what a user may want to exclude, or to",
      "rescale against a national fertilizer total."),
      fmt(bm, "%.1f"), fmt(bp, "%.1f%%")), width = 138)))
    if (!is.null(ct) && nrow(ct)) {
      out <- c(out, "   countries holding it (own values kept):")
      top <- seq_len(min(6, nrow(ct)))
      for (i in top)
        out <- c(out, sprintf(
          "      %s: %s under %g kg N/ha = %.0f%% of its crop area, mean there %.1f kg N/ha",
          cname(ct$code[i]), fmha(ct$mha_below[i]), thr, ct$share_below[i],
          ct$mean_below[i]))
      if (nrow(ct) > max(top))
        out <- c(out, sprintf("      and %d more countries (%.2f Mha together)",
          nrow(ct) - max(top), sum(ct$mha_below[-top])))
    }
  } else {
    out <- c(out, "   Every data-backed value of this crop stands.")
  }
  c(out, "")
}
if (!is.null(qual))
  text_page(c(fl_head, unlist(lapply(names(qov), fl_block))),
            "Per-crop suspect low rates and their justifications")

# -- per-crop pages
for (crop in crops) {
  st <- per_crop[[crop]]

  # map page: original | final | change | levels
  par(mfrow = c(2, 2), mar = c(3, 3, 3, 4))
  own <- st$own
  zlim <- if (!is.null(st$orig))
    suppressWarnings(quantile(c(st$orig[own], st$gf[own]), c(0.01, 0.99),
                              na.rm = TRUE)) else c(0, 1)
  if (!all(is.finite(zlim))) zlim <- c(0, 1)
  if (diff(zlim) == 0) zlim <- zlim + c(0, 1)
  draw_map(st$lon, st$lat, st$orig, zlim, col_ramp,
           paste0(crop, ": original (aggregated NPKGRIDS, 0.5deg)"))
  draw_map(st$lon, st$lat, st$gf, zlim, col_ramp,
           paste0(crop, ": FINAL gap-filled product (same colour scale)"))
  d <- if (!is.null(st$orig)) st$gf - st$orig else NULL
  if (!is.null(d)) {
    dm <- suppressWarnings(quantile(abs(d[own]), 0.99, na.rm = TRUE))
    if (!is.finite(dm) || dm == 0) dm <- 1
    draw_map(st$lon, st$lat, d, c(-dm, dm), diff_ramp,
             paste0(crop, ": final - original on original cells [kg N/ha]"))
  } else {
    plot.new(); plot.window(c(0, 1), c(0, 1))
    title(main = "original product not found")
  }
  draw_map(st$lon, st$lat, st$lvl, NULL, NULL,
           paste0(crop, ": gap-fill level"),
           breaks = seq(-0.5, 3.5, by = 1), levels = TRUE)

  # text page: reasons + quality + before/after
  q <- if (!is.null(qual) && crop %in% names(qual)) qual[[crop]] else NULL
  g <- if (!is.null(gsum)) gsum[[crop]] else NULL
  thr <- qov[[crop]][["suspect_threshold"]]          # 0 = nothing named

  L <- c(sprintf("%s - quality (native grid, area-weighted):", crop))
  L <- c(L, if (!is.null(q)) sprintf(
    "  data-backed (Nset 1-9): %.1f%% of crop area | NPKGRIDS self-fill: %.1f%% | mean Nqual %.2f",
    100 * q$share_data, 100 * q$share_filled, q$qual_mean)
    else "  (quality summary not available - run tools/identify_too_low.R)")
  L <- c(L, "")
  nte <- pnote(crop)
  L <- c(L, "  Suspect low rates - reported here, NOT screened (values are kept):")
  if (!is.na(thr) && thr > 0) {
    L <- c(L, sprintf(
      "     suspect threshold %g kg N/ha; %s Mha (%s of the grown area) sits",
      thr, fmt(qov[[crop]][["product_below_mha"]], "%.1f"),
      fmt(qov[[crop]][["product_below_pct"]], "%.1f%%")))
    L <- c(L, "     below it and keeps its own value. NPKGRIDS cannot show that",
      "     such a country total is too low (its Nqual flag has no direction),",
      "     and the national/global mean available here would be wrong there.")
  } else {
    L <- c(L, "     no low population of this crop's distribution passed both",
      "     tests (separation and extremity), so there is nothing to flag here.")
  }
  L <- c(L, sprintf("     Own spread: fence %s kg N/ha (Q1 %s, Q3 %s).",
    fmt(qov[[crop]][["lower_fence"]], "%.1f"),
    fmt(qov[[crop]][["q1_data"]], "%.1f"),
    fmt(qov[[crop]][["q3_data"]], "%.1f")))
  if (!is.na(nte))
    L <- c(L, paste0("     identified from the distribution: ",
                     strwrap(nte, width = 138)))
  L <- c(L, "")
  L <- c(L, "Why cells have the value they have (cells / grown area):")
  for (k in 0:3)
    L <- c(L, sprintf("  %s: %s cells, %.2f Mha (%.1f%%)",
      LEV_LAB[k + 1], format(st$cells[[as.character(k)]], big.mark = " "),
      st$gmha[k + 1],
      if (sum(st$gmha) > 0) 100 * st$gmha[k + 1] / sum(st$gmha) else 0))
  L <- c(L, sprintf("  own-value cells: %s | omitted low quality (level 3): %s | filled empty cells (levels 1+2): %s",
    format(st$cells[["0"]], big.mark = " "),
    format(sum(unlist(st$cells[c("3")])), big.mark = " "),
    format(sum(unlist(st$cells[c("1", "2")])), big.mark = " ")), "")
  L <- c(L, "The diff map is nonzero even on level-0 cells where a block mixed",
    "data-backed cells with NPKGRIDS self-fills: the product keeps the",
    "data-backed-only mean, the original shows the all-cells mean.", "")

  if (!is.null(g)) {
    # level 3: cells whose rate was NPKGRIDS self-fill only
    lq <- g$lq_mha; lqc <- g$lq_cells
    if (length(lq)) {
      ord <- order(-lq); lq <- lq[ord]; lqc <- lqc[names(lq)[ord]]
      L <- c(L, "Omitted low quality (level 3): NPKGRIDS had no own data there -",
             "  its rate came only from its neighbour/crop-group fill, so the cell",
             "  is refilled with the national/global mean:")
      for (i in seq_along(lq))
        L <- c(L, sprintf("  %s: %d cells, %s",
          cname(names(lq)[i]), lqc[i], fmha(lq[i])))
      L <- c(L, "")
    }
    nd <- g$nodata_mha
    if (length(nd)) {
      nd_all <- sort(nd, decreasing = TRUE)
      nd <- nd_all[seq_len(min(12, length(nd_all)))]
      more <- length(nd_all) - length(nd)
      L <- c(L, "Countries without usable crop data for this crop (their land gets",
             "  the global mean, level 2):")
      lst <- paste(vapply(names(nd), function(k)
        sprintf("%s (%s)", cname(k), fmha(nd[k])), character(1)), collapse = ", ")
      if (more > 0)
        lst <- paste0(lst, sprintf(", and %d more (total %s over all such countries)",
          more, fmha(sum(nd_all))))
      L <- c(L, paste0("  ", strwrap(lst, width = 138)))   # wrap: fits the page
      L <- c(L, "")
    }
  }

  if (!is.null(st$stats)) {
    L <- c(L, "Final vs original product (on the original crop cells, like-for-like):")
    for (i in seq_len(nrow(st$stats))) {
      is_cellcnt <- grepl("cells", st$stats$metric[i])
      fv <- function(v) if (is_cellcnt) format(round(v), big.mark = " ",
        scientific = FALSE) else sprintf("%.2f", v)
      L <- c(L, sprintf("  %s: original %s -> final %s", st$stats$metric[i],
        fv(st$stats$original[i]), fv(st$stats$final[i])))
    }
  }
  text_page(L, paste0(crop, " - gap-fill reasons and product comparison"))
  cat(sprintf("[%d/%d] %s -> report pages\n", which(crops == crop), length(crops), crop))
}
dev.off()

cat("\nReport written:\n  ", pdf_file,
    "\n  ", file.path(REPORT_DIR, "level_accounting.csv"),
    "\n  ", file.path(REPORT_DIR, "quality_overview.csv"), "\n")
