# ============================================================================
# Flag suspect too-low fertilizer rates for NPKGRIDS crops (nutrient N)
# ============================================================================
# DIAGNOSTIC STAGE - it changes the report, never the product.
#
# NPKGRIDS spatializes tabular national statistics onto crop area, so a country
# whole of very low rates can be either of two things: an artefact of a national
# total spread over a large area, or genuinely low-input agriculture. Nothing in
# NPKGRIDS separates the two - its Nqual flag is an ABSOLUTE deviation of the
# country total from FAOSTAT/IFASTAT (Eq. 16), so it has no direction, and it is
# country-by-nutrient, not crop-specific. This tool therefore does not decide
# which countries to discard; it names the low populations that exist, states
# how big they are and where they are, and the final report prints that.
# gapfill_npkgrids_0p5deg.R keeps every data-backed value it is given.
#
# What is reported per crop (see SUSPECT_ in npkgrids_pipeline_settings.R): a
# low population is named SUSPECT when it is both SEPARATED from the main
# distribution and lies below the crop's own lower fence. Neither test bounds
# how much area it covers - a threshold rule fixes a position, not a mass - so
# the covered share is printed as a measurement, not held to an assumed
# outlier rate.
#
# Nset codes (from the official construction code, CODES.zip, and the 'Dataset'
# attribute of the NPKGRIDS set variable):
#   1 MFM  2 FUBC18_IDV  3 FUBC18_AGG  4 HFUBC  5 US  6 BY  7 GB  8 AU
#   9 FUBC18_IDV+HFUBC average   |   10 NEIGHBOR (gap-filled from bordering
#   subnational units)   |   11 CROPGROUP (gap-filled from similar crops)
# Data-backed sets: 1-9. NPKGRIDS self-filled: 10, 11 - those cells are
# gapfill_level 3 in the product and are excluded from this analysis, which uses
# only the data-backed cells.
#
# Run (outside the sandbox, from the repository root):
#   source("tools/identify_too_low.R")
# Crops, paths and the SUSPECT test come from
# npkgrids_pipeline_settings.R; THRESHOLDS below is tool-local.
# Requires the 0.5 deg country mask cache built by gapfill_npkgrids_0p5deg.R
# (skips the country sections when absent).
# ============================================================================
suppressMessages(library(ncdf4))

# ---- tool-specific settings -------------------------------------------------
# THRESHOLDS: candidate lower boundaries [kg N/ha] to report; the crop list and
# the outlier-test parameters come from the shared settings.
THRESHOLDS <- c(2, 5, 10, 15, 20)   # candidate lower boundaries [kg N/ha]

# npkgrids_pipeline_settings.R is pure definitions + Sys.getenv(), so it
# is always read fresh: a long-lived R session can never work from stale
# settings variables.
.np_cfg <- "npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg)) .np_cfg <- "../npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg))
  stop("npkgrids_pipeline_settings.R not found - run from the repository root")
source(.np_cfg)
MASK_CACHE <- file.path(GAP_DIR, "country_mask_0p5deg.rds")
FACTOR <- AGG_FACTOR

# ---- helpers (conventions as in aggregate_npkgrids_0p5deg.R) ---------------
orient_lonlat <- function(mat, lon, lat, label) {
  nr <- nrow(mat); nc <- ncol(mat); nl <- length(lon); na <- length(lat)
  if (nr == nl && nc == na) return(mat)
  if (nr == na && nc == nl) { message("transposing ", label); return(t(mat)) }
  stop("incompatible dims for ", label)
}
block_coord <- function(coord, factor) colMeans(matrix(coord, nrow = factor))
# Nearest index on `axis` for each value of x. Both may be unsorted (a wrapped
# -180-based axis jumps at 0 after %% 360), so sort the query for findInterval
# and map the result back.
nearest_idx <- function(x, axis, wrap = FALSE, tol = 0.4) {
  if (wrap) { axis <- axis %% 360; x <- x %% 360 }
  o  <- order(x)
  xs <- x[o]
  s  <- order(axis)                    # axis -> sorted position map
  ax <- axis[s]
  i  <- pmin(pmax(findInterval(xs, ax), 1L), length(ax) - 1L)
  pick <- ifelse(abs(ax[i] - xs) <= abs(ax[i + 1L] - xs), s[i], s[i + 1L])
  if (max(abs(axis[pick] - xs)) > tol)
    stop(sprintf("axis alignment off by %.3f deg", max(abs(axis[pick] - xs))))
  res <- integer(length(x)); res[o] <- pick
  res
}
wmean  <- function(x, w) sum(x * w) / sum(w)
wquant <- function(x, w, probs) {          # weighted empirical quantiles
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- (cumsum(w) - 0.5 * w) / sum(w)
  approx(cw, x, xout = probs, rule = 2)$y
}

setlab <- c("0/none", "1 MFM", "2 FUBC_IDV", "3 FUBC_AGG", "4 HFUBC", "5 US",
  "6 BY", "7 GB", "8 AU", "9 IDV+HFUBC", "10 NEIGHBOR", "11 CROPGROUP")

# ---- crop selection ---------------------------------------------------------
npk_all <- list.files(NPKGRIDS_DIR, pattern = "NPKGRIDSv[0-9.]+_.*[.]nc$",
  recursive = TRUE)
ALL_CROPS <- sort(unique(sub(".*NPKGRIDSv[0-9.]+_(.*)[.]nc$", "\\1", npk_all)))
crops <- if (identical(CROPS, "all")) ALL_CROPS else
  if (identical(CROPS, "ggcmi")) GGCMI_CROPS else CROPS
unknown <- setdiff(crops, ALL_CROPS)
if (length(unknown))
  warning("not NPKGRIDS crops, skipped: ", paste(unknown, collapse = ", "))
crops <- intersect(crops, ALL_CROPS)
if (!length(crops))
  stop("no crops to assess among the NPKGRIDS files in ", NPKGRIDS_DIR)

suspects <- list()            # crop -> suspect low population (SUSPECT_FILE)
qual_sum <- list()          # crop -> quality overview for the final report

for (crop in crops) {

  cat(sprintf("\n\n===================== %s =====================\n", crop))

  # ---- read native crop-nutrient layer + harvested area ----------------------
  fnpk <- list.files(NPKGRIDS_DIR, pattern = paste0("NPKGRIDSv[0-9.]+_", crop,
    "[.]nc$"), full.names = TRUE, recursive = TRUE)
  fcg  <- list.files(CROPGRIDS_DIR, pattern = paste0("CROPGRIDSv[0-9.]+_", crop,
    "[.]nc$"), full.names = TRUE, recursive = TRUE)
  if (length(fnpk) != 1 || length(fcg) != 1) {
    warning(sprintf("crop %s: expected one NPKGRIDS and one CROPGRIDS file, found %d / %d -- skipped",
      crop, length(fnpk), length(fcg)))
    next
  }

  nc <- nc_open(fnpk)
  lon <- ncvar_get(nc, "lon"); lat <- ncvar_get(nc, "lat")
  rate <- orient_lonlat(ncvar_get(nc, paste0(NUTRIENT, "rate")), lon, lat, "rate")
  setv <- orient_lonlat(ncvar_get(nc, paste0(NUTRIENT, "set")), lon, lat, "set")
  qual <- orient_lonlat(ncvar_get(nc, paste0(NUTRIENT, "qual")), lon, lat, "qual")
  nc_close(nc)
  ncw <- nc_open(fcg)
  lonw <- ncvar_get(ncw, "lon"); latw <- ncvar_get(ncw, "lat")
  area <- orient_lonlat(ncvar_get(ncw, WEIGHT_VAR), lonw, latw, WEIGHT_VAR)
  nc_close(ncw)
  if (!isTRUE(all.equal(lon, lonw)) || !isTRUE(all.equal(lat, latw))) {
    warning("crop ", crop, ": grid mismatch NPKGRIDS vs CROPGRIDS -- skipped")
    next
  }

  v <- is.finite(area) & area > 0 & is.finite(rate) & rate >= 0
  cat(sprintf("== %s %s: crop cells with area>0 and valid rate: %d (%.1f Mha)\n",
    crop, NUTRIENT, sum(v), sum(area[v]) / 1e6))
  r <- rate[v]; a <- area[v]; q <- qual[v]
  s <- ifelse(is.na(setv[v]), -99L, as.integer(setv[v]))
  data_set <- s >= 1 & s <= 9
  filled   <- s == 10 | s == 11

  # ---- A: per-set breakdown ---------------------------------------------------
  cat("\nA. per Nset source (share = of crop area; rate = area-weighted):\n")
  for (k in sort(unique(s))) {
    m <- s == k
    lab <- if (k >= 0 && k < length(setlab)) setlab[k + 1] else paste("set", k)
    cat(sprintf("   %14s | %8.2f Mha %5.1f%% | mean %6.1f | p10 %5.1f p50 %5.1f | qual %.2f\n",
      lab, sum(a[m]) / 1e6, 100 * sum(a[m]) / sum(a), wmean(r[m], a[m]),
      wquant(r[m], a[m], c(0.1, 0.5))[1], wquant(r[m], a[m], c(0.1, 0.5))[2],
      mean(q[m], na.rm = TRUE)))
  }

  # ---- B: weighted quantiles by group ----------------------------------------
  cat("\nB. area-weighted rate quantiles [kg/ha]:\n")
  grp <- list(data = data_set, filled = filled, all = rep(TRUE, length(r)))
  for (gn in names(grp)) {
    g <- grp[[gn]]
    if (!any(g)) next
    qs <- wquant(r[g], a[g], c(0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5))
    cat(sprintf("   %6s p0.5 %5.2f | p1 %5.2f | p2.5 %5.2f | p5 %5.2f | p10 %5.2f | p25 %5.2f | p50 %6.1f\n",
      gn, qs[1], qs[2], qs[3], qs[4], qs[5], qs[6], qs[7]))
  }

  # ---- C: area histogram of data-backed rates --------------------------------
  cat("\nC. crop area in data-backed (set 1-9) rate bins:\n")
  brk <- c(0, 1, 2, 3, 5, 10, 15, 20, 30, 50, 100, Inf)
  ib  <- findInterval(r[data_set], brk)
  tot <- sum(a)
  for (b in seq_along(brk)[-1]) {
    m <- ib == b
    if (!any(m)) next
    cat(sprintf("   [%6.0f,%6.0f) %8.2f Mha (%4.1f%% of crop area, cum below %5.1f%%)\n",
      brk[b], brk[b + 1], sum(a[m]) / 1e6, 100 * sum(a[m]) / tot,
      100 * sum(a[data_set][ib < b]) / tot))
  }

  # ---- D: candidate thresholds ------------------------------------------------
  cat("\nD. area below candidate thresholds (descriptive, data-backed only):\n")
  for (t in THRESHOLDS) {
    bd <- data_set & r < t; bf <- filled & r < t
    cat(sprintf("   T=%4.0f | data-backed %7.2f Mha (%4.1f%% of all crop area, %4.1f%% of data area) | NPKGRIDS-filled %7.2f Mha\n",
      t, sum(a[bd]) / 1e6, 100 * sum(a[bd]) / tot,
      100 * sum(a[bd]) / sum(a[data_set]), sum(a[bf]) / 1e6))
  }

  # ---- country codes of the native cells (0.5 deg mask cache, optional) -------
  cv <- NULL                                 # country code per valid native cell
  if (file.exists(MASK_CACHE)) {
    cm <- readRDS(MASK_CACHE)
    blo <- block_coord(lon, FACTOR); bla <- block_coord(lat, FACTOR)
    colmap <- nearest_idx(blo, attr(cm, "lon"), wrap = TRUE)
    rowmap <- nearest_idx(bla, attr(cm, "lat"))
    cty <- cm[colmap[ceiling(seq_along(lon) / FACTOR)],
              rowmap[ceiling(seq_along(lat) / FACTOR)]]      # native lon x lat
    cv <- as.character(c(cty[v]))
  }

  # ---- E: where the sub-threshold area lies (by country) ----------------------
  if (!is.null(cv)) {
    tot_c <- tapply(a, cv, sum, na.rm = TRUE)
    cat("\nE. countries with most data-backed area below T (below/total Mha):\n")
    for (t in THRESHOLDS) {
      bd <- data_set & r < t
      bel <- tapply(a[bd], cv[bd], sum, na.rm = TRUE)
      bel <- sort(bel, decreasing = TRUE)[seq_len(min(12, sum(bel > 0, na.rm = TRUE)))]
      cat(sprintf("   T=%4.0f: %s\n", t, paste(sprintf("%s[%.2f/%.1f]",
        names(bel), bel / 1e6, as.numeric(tot_c[names(bel)]) / 1e6),
        collapse = " ")))
    }
  } else {
    cat("\nE. country section skipped (", MASK_CACHE, " missing)\n", sep = "")
  }

  # ---- F: same candidates on the 0.5deg aggregated product --------------------
  ar <- aa <- NULL; va <- NULL            # kept for the suspect statistics below
  fagg <- file.path(AGG_DIR, paste0("NPKGRIDS_0p5deg_", crop, ".nc"))
  if (file.exists(fagg)) {
    na_ <- nc_open(fagg)
    ar <- ncvar_get(na_, paste0(NUTRIENT, "rate")); aa <- ncvar_get(na_, WEIGHT_VAR)
    nc_close(na_)
    va <- is.finite(aa) & aa > 0 & is.finite(ar) & ar >= 0
    cat(sprintf("\nF. 0.5deg aggregated product: %d grown cells, %.1f Mha\n",
      sum(va), sum(aa[va]) / 1e6))
    qs <- wquant(ar[va], aa[va], c(0.01, 0.05, 0.1, 0.25, 0.5))
    cat(sprintf("   quantiles: p1 %5.2f | p5 %5.2f | p10 %5.2f | p25 %5.2f | p50 %6.1f\n",
      qs[1], qs[2], qs[3], qs[4], qs[5]))
    for (t in THRESHOLDS)
      cat(sprintf("   area below T=%4.0f: %7.2f Mha (%4.1f%%) in %d cells\n",
        t, sum(aa[va & ar < t]) / 1e6,
        100 * sum(aa[va & ar < t]) / sum(aa[va]), sum(va & ar < t)))
  }

  # ---- SUSPECT: low-population test + quality summary persist -----------------
  # A low population is NAMED when it is both SEPARATED and STATISTICALLY
  # EXTREME (see npkgrids_pipeline_settings.R); no fixed candidate threshold.
  # Naming it is a statement in the report, not a change to the product: the
  # gap-fill keeps every data-backed value, because neither NPKGRIDS nor these
  # two tests can tell a low-input population from a spatialization artefact,
  # and a national/global mean substitute would be wrong wherever it landed.
  # Test 1, separation: bin the data-backed (set 1-9) rates into SUSPECT_GAP_BIN
  # kg/ha bins and look for a SEPARATED low pile - the lower edge of the first
  # band of SUSPECT_GAP_BINS consecutive near-empty bins (each holding
  # < SUSPECT_GAP_SHARE of the crop's data-backed area) with a material pile
  # below (>= SUSPECT_TAIL_SHARE) and the main distribution above
  # (>= SUSPECT_BODY_SHARE). No such band means the rates rise continuously from
  # zero: no separated pile, no threshold - crops with very low inputs across
  # the board end up here by evidence.
  # Test 2, extremity: the candidate must lie below the crop's robust lower
  # fence, exp(Q1 - SUSPECT_FENCE_K * IQR) of the area-weighted log rates. A
  # valley proves that a second population exists, not that it is an artefact -
  # a pile reaching up to the fence is real low-input management and is not
  # named. Candidates only grow with k while the fence is fixed, so one gate
  # after the loop decides.
  # What is written to SUSPECT_FILE: the threshold, the test statistics, the
  # share of the crop's area it covers, the countries that hold that area and
  # how much of the 0.5 deg product lies under it. Metrics also persist in
  # QUALITY_SUMMARY_FILE for tools/report_npkgrids_product.R.
  data_area <- sum(a[data_set])
  tail_frac <- if (data_area > 0)
    sum(a[data_set & r < SUSPECT_TAIL_RATE]) / data_area else 0  # descriptive
  thr <- NA_real_; note_txt <- NA_character_
  fence <- NA_real_; pile_pct <- NA_real_; q1_log <- q3_log <- NA_real_
  ctab <- NULL                           # countries holding the named area
  below_mha <- below_pct <- NA_real_     # product area under the threshold
  if (isTRUE(SUSPECT_IDENTIFY)) {
    thr <- 0
    if (data_area <= 0) {
      note_txt <- "no data-backed area to test"
    } else {
      # lower fence of the crop's own spread; log scale because the rates span
      # orders of magnitude (the IQR of log rates is scale free)
      pos <- data_set & is.finite(r) & r > 0
      if (sum(a[pos]) > 0) {
        ql <- wquant(log(r[pos]), a[pos], c(0.25, 0.75))
        q1_log <- exp(ql[1]); q3_log <- exp(ql[2])
        fence <- q1_log * exp(-SUSPECT_FENCE_K * max(0, log(q3_log) - log(q1_log)))
      }
      ftxt <- if (is.na(fence)) "undefined (the rates do not vary)" else
        sprintf("%g kg N/ha", fence)
      br <- seq(0, SUSPECT_GAP_BIN * (1L + as.integer(
             max(r[data_set], na.rm = TRUE) / SUSPECT_GAP_BIN)),
             by = SUSPECT_GAP_BIN)
      nbn <- length(br) - 1L
      sh <- as.numeric(tapply(a[data_set],
        factor(findInterval(r[data_set], br), levels = seq_len(nbn)), sum))
      sh[is.na(sh)] <- 0                       # empty bins
      sh <- sh / data_area                     # SHARES of the data-backed area
      below <- cumsum(sh)                      # below[k] = share < k bins
      gap_txt <- NA_character_
      for (k in seq_len(max(1L, nbn - SUSPECT_GAP_BINS))) {
        if (k + SUSPECT_GAP_BINS > nbn) break
        if (all(sh[(k + 1L):(k + SUSPECT_GAP_BINS)] < SUSPECT_GAP_SHARE) &&
            below[k] >= SUSPECT_TAIL_SHARE &&
            1 - below[k + SUSPECT_GAP_BINS] >= SUSPECT_BODY_SHARE) {
          thr <- br[k + 1L]
          pile_pct <- 100 * below[k]
          gap_txt <- sprintf(paste(
            "separated: %.1f%% of the data-backed area piles below %g kg N/ha",
            "and %d bin%s of %g kg N/ha above it are empty before the main",
            "distribution resumes (%.1f%% above %g)"),
            pile_pct, thr, SUSPECT_GAP_BINS,
            if (SUSPECT_GAP_BINS > 1) "s" else "", SUSPECT_GAP_BIN,
            100 * (1 - below[k + SUSPECT_GAP_BINS]),
            thr + SUSPECT_GAP_BINS * SUSPECT_GAP_BIN)
          break
        }
      }
      if (thr > 0 && (is.na(fence) || thr >= fence)) {
        # separated but not extreme -> a population we cannot call an artefact
        note_txt <- sprintf(paste(
          "%s - but NOT extreme: %g kg N/ha is at or above the crop's own lower",
          "fence of %s (Q1 - %g x IQR of the area-weighted log rates), so it",
          "cannot be told apart from real low-input management and is not named"),
          gap_txt, thr, ftxt, SUSPECT_FENCE_K)
        thr <- 0
      } else if (thr > 0) {
        note_txt <- sprintf(paste(
          "%s - and it is extreme: %g kg N/ha is below the crop's own lower",
          "fence of %s (Q1 - %g x IQR of the area-weighted log rates), so the",
          "low population under %g kg N/ha is named SUSPECT. Its values stay in",
          "the product; the countries that hold it are listed below"),
          gap_txt, thr, ftxt, SUSPECT_FENCE_K, thr)
      } else {
        note_txt <- paste("no separated low pile: no band of near-empty",
          "bins separates a material low tail from the main distribution - the",
          "data-backed area rises continuously from zero, nothing to name")
      }
    }
    cat(sprintf("\nSUSPECT. %s\n",
      if (thr > 0) sprintf("suspect low population named: under %g kg N/ha", thr)
      else "no suspect low population"))
    cat("      ", note_txt, "\n", sep = "")
    cat(sprintf("      data-backed spread: Q1 %s | Q3 %s | fence (Q1 - %g x IQR",
      if (is.na(q1_log)) "n/a" else sprintf("%.1f", q1_log),
      if (is.na(q3_log)) "n/a" else sprintf("%.1f", q3_log), SUSPECT_FENCE_K))
    cat(sprintf(" of log rates) %s\n",
      if (is.na(fence)) "n/a" else sprintf("%.1f kg N/ha", fence)))

    # ---- where the named population sits --------------------------------------
    # Countries of the native grid that hold the area under the threshold, and
    # how much of the 0.5 deg product lies under it. Reported, not acted on:
    # gapfill_npkgrids_0p5deg.R keeps those values, NPKGRIDS gives no way to
    # tell them from genuinely low-input agriculture (see the header).
    if (thr > 0 && !is.null(cv)) {
      dm <- data_set & !is.na(cv)                   # data-backed, country known
      bm <- dm & r < thr
      ct_area  <- tapply(a[dm], cv[dm], sum, na.rm = TRUE)
      ct_mass  <- tapply(a[dm] * r[dm], cv[dm], sum, na.rm = TRUE)
      bel      <- tapply(a[bm], cv[bm], sum, na.rm = TRUE)
      bel_mass <- tapply(a[bm] * r[bm], cv[bm], sum, na.rm = TRUE)
      nm <- names(bel)[!is.na(bel) & bel > 0]
      nm <- nm[order(-as.numeric(bel[nm]))]
      if (length(nm))
        ctab <- data.frame(
          code         = nm,
          mha_below    = as.numeric(bel[nm]) / 1e6,
          mha_data     = as.numeric(ct_area[nm]) / 1e6,
          share_below  = 100 * as.numeric(bel[nm]) / as.numeric(ct_area[nm]),
          mean_below   = as.numeric(bel_mass[nm]) /
                           pmax(as.numeric(bel[nm]), 1e-30),
          country_mean = as.numeric(ct_mass[nm]) /
                           pmax(as.numeric(ct_area[nm]), 1e-30),
          row.names = NULL, stringsAsFactors = FALSE)
      cat(sprintf("      %d countries hold that area; largest: %s\n",
        length(nm),
        if (length(nm)) sprintf("country %s, %.2f Mha at mean %.1f kg N/ha (%.0f%% of its crop area)",
          nm[1], ctab$mha_below[1], ctab$mean_below[1], ctab$share_below[1])
        else "none"))
    }
    if (thr > 0 && !is.null(va) && sum(aa[va]) > 0) {
      b <- va & ar < thr
      below_mha <- sum(aa[b]) / 1e6
      below_pct <- 100 * sum(aa[b]) / sum(aa[va])
      cat(sprintf("      in the 0.5deg product: %.2f Mha (%.1f%% of grown area, %d cells) under %g\n",
        below_mha, below_pct, sum(b), thr))
    }
    suspects[[crop]] <- list(threshold = thr, note = note_txt,
                             q1 = q1_log, q3 = q3_log, fence = fence,
                             pile_pct = pile_pct, countries = ctab,
                             product_below_mha = below_mha,
                             product_below_pct = below_pct)
  }

  qual_sum[[crop]] <- list(
    crop_area_mha   = sum(a) / 1e6,
    share_data      = sum(a[data_set]) / sum(a),   # Nset 1-9 (own sources)
    share_filled    = sum(a[filled]) / sum(a),     # Nset 10/11 (NPKGRIDS fills)
    qual_mean       = weighted.mean(q, a, na.rm = TRUE),  # mean Nqual flag
    q_data          = wquant(r[data_set], a[data_set], c(0.01, 0.05, 0.1, 0.5)),
    below_mha       = vapply(THRESHOLDS, function(t)
      sum(a[data_set & r < t]) / 1e6, numeric(1)),
    tail_pct        = 100 * tail_frac,             # data area < SUSPECT_TAIL_RATE
    suspect_threshold = thr,                       # 0 = nothing named
    suspect_q1        = q1_log,                    # test 2 inputs, kg N/ha
    suspect_q3        = q3_log,
    suspect_fence     = fence,                     # test 2: lower Tukey fence
    suspect_pile_pct  = pile_pct,                  # % of data area under it
    suspect_note      = note_txt
  )
}

if (isTRUE(SUSPECT_IDENTIFY) && length(suspects)) {
  saveRDS(suspects, SUSPECT_FILE)
  cat(sprintf("\nWrote the suspect low populations to %s\n", SUSPECT_FILE))
  cat("These are reported only - gapfill_npkgrids_0p5deg.R keeps every",
      "\ndata-backed value, so the products do not depend on this stage.\n",
      sep = "")
}

if (length(qual_sum)) {
  saveRDS(qual_sum, QUALITY_SUMMARY_FILE)
  cat(sprintf("\nWrote per-crop quality summary to %s\n", QUALITY_SUMMARY_FILE))
}

cat("\nReading the result: NPKGRIDS is spatialized per subnational unit, so a\n",
  "low population appears as large uniform patches of native cells, which is\n",
  "what the gap test measures. Separation says a second population exists, not\n",
  "that it is wrong - the area it covers is printed as a measurement, and only",
  "\na national or global N total (FAOSTAT RFN, IFASTAT) could say whether such",
  "\na country total is too low, which this pipeline does not fetch.\n", sep = "")
