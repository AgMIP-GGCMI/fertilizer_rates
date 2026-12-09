#!/usr/bin/env Rscript
#
# tools/diag_qual_set.R -- report the quality flags that NPKGRIDS itself ships
# (<NUT>qual and <NUT>set) per crop x country, and compare them with the
# suspect threshold tools/identify_too_low.R names for low mean rates. Answers
# the question "can the dataset's own flags say whether a country's low rate is
# wrong?". They cannot: QF and QI are ABSOLUTE deviations of the country's total
# from the FAO/IFA totals, so they carry no direction, and they are
# country-by-nutrient, identical for every crop of that country.
#
# Flags, from the files themselves and the NPKGRIDS build code (CODES/CODES):
#   <NUT>set   code of the "best-fit" source used for a country x crop; the
#              legend is stored in the nc files as the 'Dataset' attribute:
#                1 MFM  2 FUBC18-IDV  3 FUBC18-AGG  4 HFUBC  5 US  6 BY
#                7 UK  8 AU  9 FUBC18-IDV+HFUBC (average of a tie)
#                10 NEIGHBOR  11 CROPGROUP
#              1 (MFM = Mueller et al. fertilizer maps) is itself gridded
#              (0.0833 deg, ~2000 vintage, built from national/subnational
#              statistics on Monfreda masks); 2/3/4 are tabulated national
#              values, which NPKGRIDS spatializes following MFM's within-country
#              pattern (paper Eq. 7). 10 and 11 are NPKGRIDS' OWN gap-fills
#              (TABULATE_3_NEIGHBOR.m / TABULATE_4_CROPGROUP.m, endogenous
#              quality Qk = 0).
#   <NUT>qual  nanmean of Qk (source quality: crop specificity / administrative
#              resolution / synchrony), QF (agreement with FAO totals) and QI
#              (agreement with IFA totals) -- TABULATE_5_FinalDataQuality.m.
#              QF and QI are COUNTRY totals summed over all crops.
#
# Run (outside the sandbox): edit the settings below, then
#   source("tools/diag_qual_set.R")        # default: the 13 GGCMI crops, N
#
# Requires: ncdf4. Writes per-country CSVs and a qual-vs-rate PDF to
# NPKGRIDS_QUALSET_DIR. Defaults to N only: the qual/set fields and the
# 'Dataset' legend are fertilizer-specific, and the P/K flags are not needed
# for the N gap-fill judgement (set NUTS to also process the others).
# The console report uses the "major crop countries" of each crop (top
# countries by area until TOPFRAC of the crop's global area is covered, each
# at least MINAREA_HA, at most MAXCTRY). The scatter plots show EVERY
# admin unit of the country mask with at least PLOTMIN_HA (default 0, so
# everything): the mask is FAO-style and holds disputed / sub-national units as
# their own codes, which therefore appear as own points. Marker size and
# transparency both grow with harvested area and units are drawn largest
# first, so a small unit that shares rate and qual with a large one is still
# visible. Units with mean rate 0/NA have no place on the log axis and are put
# on the left rate axis (marked "0"), units with NA qual cannot be plotted at
# all and are counted in the subtitle. Labels: units that are mostly NPKGRIDS'
# own fills (red) and the rate-0 units are always named; countries below the
# rate floor are named largest-first up to MAXLAB (0 = none of those).
# Labels are drawn at LABCEX (default 0.45), may run outside the panel (xpd)
# and are placed greedily to avoid overlapping each other.

if (!requireNamespace("ncdf4", quietly = TRUE)) stop("package 'ncdf4' required")
suppressMessages(library(ncdf4))
# keep every warning (default buffer is 50) for the summary at the end
options(nwarnings = 1e5)

# ------------------------------------------------------------- tool settings
# Nutrients to report. N only by default: the qual/set flags are
# fertilizer-specific, and the P/K flags say nothing about the N gap-fill
# judgement this tool exists for. Set e.g. NUTS <- c("N", "P2O5", "K2O") to
# also report the others. (The crop list comes from the shared settings.)
NUTS       <- "N"
# "major crop countries" selection: countries sorted by crop area until TOPFRAC
# of the crop's global area is covered, with a hard area floor and country cap.
# A FIXED area floor (e.g. 0.5 Mha) would leave minor crops (sugarbeet) with a
# single country / a single plotted point.
MINAREA_HA <- 1e5          # hard country floor [ha]
PLOTMIN_HA <- 0            # scatter floor (0 = all units)
TOPFRAC    <- 0.98
MAXCTRY    <- 60L
NLOW       <- 12L          # lowest-rate countries shown
QUALGATES  <- c(0.5, 0.6, 0.7)
LABCEX     <- 0.45         # scatter label size
MAXLAB     <- 50L          # extra labels per panel (0 = none)

# ------------------------------------------------------------------- settings
# npkgrids_pipeline_settings.R is pure definitions + Sys.getenv(), so it
# is always read fresh: a long-lived R session can never work from stale
# settings variables.
.np_cfg <- "npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg)) .np_cfg <- "../npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg))
  stop("npkgrids_pipeline_settings.R not found - run from the repository root")
source(.np_cfg)
.np_names <- "tools/country_names.R"
if (!file.exists(.np_names)) .np_names <- "country_names.R"
if (!file.exists(.np_names))
  stop("tools/country_names.R not found - run from the repository root")
source(.np_names)
OUT_DIR <- QUALSET_DIR
COUNTRY_CACHE <- file.path(GAP_DIR, "country_mask_0p5deg.rds")

# the suspect threshold tools/identify_too_low.R named for the example crop of
# this tool (wheat), drawn as a comparison line; NA when nothing was named
.sus <- if (file.exists(SUSPECT_FILE))
  tryCatch(readRDS(SUSPECT_FILE), error = function(e) NULL) else NULL
MINMEAN <- if (!is.null(.sus$wheat$threshold) && is.finite(.sus$wheat$threshold))
             .sus$wheat$threshold else NA_real_
below_min <- function(v) !is.na(MINMEAN) & is.finite(v) & v < MINMEAN
FACTOR  <- 10L                    # native 0.05 deg -> 0.5 deg
NUT_ALL <- c("N", "P2O5", "K2O")
NSEL    <- intersect(NUTS, NUT_ALL)   # quality/set flags are per nutrient
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------- helpers
block_sum <- function(x, factor) {
  nlon <- nrow(x) / factor
  nlat <- ncol(x) / factor
  rowSums(aperm(array(x, dim = c(factor, nlon, factor, nlat)),
                c(2, 4, 1, 3)), dims = 2)
}
block_coord <- function(coord, factor) colMeans(matrix(coord, nrow = factor))

# The base pdf() fonts cover Latin-1 only, so any further character in a
# country name would draw as a box and warn about an unknown glyph width.
# Convert to the device encoding and drop what cannot be represented (the CSVs
# keep the full names).
pdf_safe <- function(x) {
  y <- iconv(x, "UTF-8", "latin1", sub = "")
  ifelse(nzchar(y), y, x)
}

# Greedy, overlap-avoiding label placement for the qual scatter (base graphics
# has none). x/y and pts$x are data values, exactly as passed to points(); the
# obstacle rectangles are in par("usr") coordinates, the way legend() reports
# its box (log units on a log axis). All collision maths is done in INCHES of
# the plot region: strwidth(units = "user") and a log axis do not mix, and
# text() wants data values back, not the log10 values the axis uses internally.
# pts$rad is the dot radius in inches. Each label is drawn at the first of 8
# candidate offsets that misses the placed labels, the obstacles and the other
# dots; if all collide, the one with the fewest collisions is used, so no label
# is dropped. Requires par(xpd = TRUE) so labels may leave the panel.
place_labels <- function(x, y, labels, cex = 0.45, col = NULL, pts = NULL,
                         obstacles = NULL, clearance = 0.03 + 0.06 * cex) {
  n <- length(labels)
  if (!n) return(invisible(TRUE))
  usr <- par("usr"); pin <- par("pin")             # pin: plot region, inches
  xl <- isTRUE(par("xlog")); yl <- isTRUE(par("ylog"))
  # data -> inches of the plot region (the log transform happens first)
  ux <- function(v) ((if (xl) log10(v) else v) - usr[1]) / diff(usr[1:2]) * pin[1]
  uy <- function(v) ((if (yl) log10(v) else v) - usr[3]) / diff(usr[3:4]) * pin[2]
  # par("usr") -> inches (no log: those values are already transformed)
  ox <- function(u) (u - usr[1]) / diff(usr[1:2]) * pin[1]
  oy <- function(u) (u - usr[3]) / diff(usr[3:4]) * pin[2]
  # inches of the plot region -> data (the inverse of ux / uy)
  i2x <- function(v) { u <- usr[1] + v / pin[1] * diff(usr[1:2]); if (xl) 10^u else u }
  i2y <- function(v) { u <- usr[3] + v / pin[2] * diff(usr[3:4]); if (yl) 10^u else u }
  px <- ux(x); py <- uy(y)
  w  <- strwidth(labels, units = "inches", cex = cex)
  h  <- strheight(labels, units = "inches", cex = cex)
  occ <- if (is.null(obstacles)) NULL else data.frame(
            x0 = ox(obstacles$x0), x1 = ox(obstacles$x1),
            y0 = oy(obstacles$y0), y1 = oy(obstacles$y1))
  if (!is.null(pts) && NROW(pts))                  # keep text off the dots
    occ <- rbind(occ, data.frame(x0 = ux(pts$x) - pts$rad,
                                 x1 = ux(pts$x) + pts$rad,
                                 y0 = uy(pts$y) - pts$rad,
                                 y1 = uy(pts$y) + pts$rad))
  # candidate directions: right, left, above, below, then the four diagonals
  ax <- c(0, 1, .5, .5, 0, 1, 0, 1)                # text adj (how the box hangs)
  ay <- c(.5, .5, 0, 1, 0, 0, 1, 1)
  sx <- c( 1, -1,  0,  0,  1, -1,  1, -1)
  sy <- c( 0,  0,  1, -1,  1,  1, -1, -1)
  for (i in seq_len(n)) {
    box_of <- function(k) {
      tx <- px[i] + sx[k] * clearance; ty <- py[i] + sy[k] * clearance
      x0 <- tx - ax[k] * w[i]; y0 <- ty - ay[k] * h[i]
      c(x0 = x0, x1 = x0 + w[i], y0 = y0, y1 = y0 + h[i])
    }
    hits <- vapply(seq_along(ax), function(k) {
      if (is.null(occ)) return(0L)
      b <- box_of(k)
      sum(b[1] < occ$x1 & b[2] > occ$x0 & b[3] < occ$y1 & b[4] > occ$y0)
    }, integer(1))
    k <- which.min(hits)[1]
    text(i2x(px[i] + sx[k] * clearance), i2y(py[i] + sy[k] * clearance),
         labels[i], cex = cex, adj = c(ax[k], ay[k]),
         col = if (is.null(col)) par("fg") else col[i])
    occ <- rbind(occ, as.data.frame(as.list(box_of(k))))
  }
  invisible(TRUE)
}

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

# Nearest-index map from a target axis onto a source axis; robust to the 0..360
# vs -180..180 longitude convention and to either latitude direction.
nearest_axis <- function(target, source, wrap = FALSE) {
  n <- length(source); ord <- order(source); s <- source[ord]
  if (wrap) {
    t2 <- target %% 360; s3 <- c(s - 360, s, s + 360)
    p <- pmin(pmax(findInterval(t2, s3), 1L), length(s3) - 1L)
    a <- s3[p]; b <- s3[p + 1L]
    useB <- abs(b - t2) <= abs(a - t2)
    k <- ifelse(useB, p + 1L, p)
    ord[((k - 1L) %% n) + 1L]
  } else {
    p <- pmin(pmax(findInterval(target, s), 1L), n - 1L)
    a <- s[p]; b <- s[p + 1L]
    ord[ifelse(abs(b - target) <= abs(a - target), p + 1L, p)]
  }
}

# Sums of a 0.5 deg field grouped by country id (gid: 1..ng, NA = not in a
# country that grows the crop).
group_sum <- function(field, gid, ng) {
  v <- as.vector(field); v[!is.finite(v)] <- 0
  g <- as.integer(gid); g[is.na(g)] <- 0L
  out <- rowsum(matrix(v, ncol = 1), group = factor(g, levels = 0:ng))
  as.vector(out[-1L, , drop = TRUE])
}

crop_files <- function(dir, prefix) {
  f <- list.files(dir, pattern = paste0(prefix, ".*[.]nc$"),
                  full.names = TRUE, recursive = TRUE)
  setNames(f, sub("[.]nc$", "", sub(paste0(".*", prefix), "", f)))
}

# Attribute text may contain non-ASCII bytes (e.g. "Cote d'Ivoire") and, when
# read back from disk, invalid UTF-8; make it byte-safe before regexing it.
ascii_safe <- function(txt) {
  x <- paste0(txt, collapse = " ")
  Encoding(x) <- "unknown"
  x <- gsub("[^ -~]", " ", x, perl = TRUE, useBytes = TRUE)
  gsub("  +", " ", x)
}

# Parses the 'Dataset' attribute of a NPKGRIDS set variable:
# " 1 = MFM; 2 = FUBC18-IDV; ...; 11 = CROPGROUP;" into a named character vector.
parse_set_labels <- function(txt) {
  parts <- unlist(strsplit(ascii_safe(txt), ";\\s*", useBytes = TRUE))
  k <- suppressWarnings(as.integer(sub(" *=.*", "", trimws(parts))))
  v <- trimws(sub("^[0-9]+ *= *", "", trimws(parts)))
  keep <- !is.na(k)
  setNames(v[keep], k[keep])
}

# 'Dataset' attribute of the NPKGRIDS set variable: "1 = MFM; 2 = FUBC18-IDV; ..."
set_labels <- function(nc, nut) {
  atts <- vapply(nc$var[[paste0(nut, "set")]]$attrs,
                 function(x) paste0(x$values, collapse = " "), character(1))
  lab <- parse_set_labels(atts[grepl("[0-9] *=", atts)])
  if (!length(lab))
    lab <- c("1" = "MFM", "2" = "FUBC18-IDV", "3" = "FUBC18-AGG", "4" = "HFUBC",
             "5" = "US", "6" = "BY", "7" = "UK", "8" = "AU", "9" = "FUBC18+HFUBC",
             "10" = "NEIGHBOR", "11" = "CROPGROUP")
  lab
}

# ---------------------------------------------------------------- input files
npk_files <- crop_files(NPKGRIDS_DIR, "NPKGRIDSv[0-9.]+_")
cat(sprintf("NPKGRIDS_DIR = %s -> %d crop files\n", NPKGRIDS_DIR, length(npk_files)))
if (!length(npk_files))
  stop("no NPKGRIDSv*.nc files found under ", NPKGRIDS_DIR,
       " (NPKGRIDS_RAW_DIR=[", NPKGRIDS_DIR, "])")
# Preset GGCMI_CROPS / "all" / explicit list come from the shared settings.
crops <- if (any(CROPS == "all")) sort(names(npk_files)) else
  if (any(CROPS == "ggcmi")) GGCMI_CROPS else CROPS
unknown <- setdiff(crops, names(npk_files))
if (length(unknown))
  warning("not NPKGRIDS crop files, skipped: ", paste(unknown, collapse = ", "))
crops <- intersect(crops, names(npk_files))
if (!length(crops))
  stop("none of: ", paste(CROPS, collapse = ", "),
       " among the NPKGRIDS crops in ", NPKGRIDS_DIR)
country_file <- .cn_mask_file()
CNAME <- country_code_map(country_file)
if (length(CNAME) < 30)
  warning("could not read country names from ",
          if (is.na(country_file)) "CROPGRIDS_DIR" else country_file,
          " - plots label cells by number")

if (!file.exists(COUNTRY_CACHE))
  stop("run gapfill_npkgrids_0p5deg.R first to create ", COUNTRY_CACHE)
mask <- readRDS(COUNTRY_CACHE)
mask_lon <- as.numeric(attr(mask, "lon")); mask_lat <- as.numeric(attr(mask, "lat"))

for (crop in crops) {
  # ------------------------------------------------------- read native fields
  nc <- nc_open(npk_files[[crop]])
  lon <- ncvar_get(nc, "lon"); lat <- ncvar_get(nc, "lat")
  # the 'Dataset' legend is nutrient-specific (the source sets of N, P2O5 and
  # K2O can differ) -> read it per selected nutrient, never reusing N's.
  LEGENDS <- lapply(NSEL, function(nu) set_labels(nc, nu))
  names(LEGENDS) <- NSEL
  # read only the selected nutrients (each nutrient is self-contained)
  raw <- lapply(NSEL, function(nu) {
    v <- lapply(c("rate", "qual", "set"), function(s) ncvar_get(nc, paste0(nu, s)))
    names(v) <- c("rate", "qual", "set")
    lapply(v, orient_lonlat, lon = lon, lat = lat, label = paste(crop, nu))
  })
  names(raw) <- NSEL
  nc_close(nc)

  ncw <- nc_open(list.files(CROPGRIDS_DIR, pattern = paste0(
    "CROPGRIDSv[0-9.]+_", gsub("([][(){}.+*?|^$\\\\/])", "\\\\\\1", crop),
    "[.]nc$"), full.names = TRUE, recursive = TRUE)[1])
  area <- orient_lonlat(ncvar_get(ncw, "harvarea"), ncvar_get(ncw, "lon"),
                        ncvar_get(ncw, "lat"), "harvarea")
  nc_close(ncw)

  # country ids on the 0.5 deg cell grid, reordered to the cached mask order
  lon05 <- block_coord(lon, FACTOR); lat05 <- block_coord(lat, FACTOR)
  code <- mask[nearest_axis(lon05, mask_lon, wrap = TRUE),
               nearest_axis(lat05, mask_lat), drop = FALSE]
  grown <- is.finite(area) & area > 0
  # `code` lives on the 0.5 deg cell grid -> bring crop presence onto it too
  grown05 <- block_sum(ifelse(grown, 1, 0), FACTOR) > 0
  codes <- sort(unique(as.vector(code[grown05 & !is.na(code)])))
  ng <- length(codes)
  if (!ng) { warning(crop, ": no countries with crop area inside the mask"); next }
  gid <- match(code, codes)

  # Major crop countries (harvested area only -> same for every nutrient):
  # top countries by area until TOPFRAC of this crop's global area is covered,
  # each >= MINAREA_HA, at most MAXCTRY of them.
  blk_area <- block_sum(ifelse(grown, area, 0), FACTOR)
  area_g <- group_sum(blk_area, gid, ng) / 1e6          # Mha per country
  ord_a <- order(area_g, decreasing = TRUE)
  cum_a <- cumsum(area_g[ord_a])
  k <- if (sum(area_g) > 0) which(cum_a >= TOPFRAC * sum(area_g))[1] else 0L
  k <- min(k, MAXCTRY, sum(area_g >= MINAREA_HA / 1e6))
  big <- logical(ng)
  if (k >= 1) big[ord_a[seq_len(k)]] <- TRUE

  tabs <- list()
  for (nu in NSEL) {
    rate <- raw[[nu]]$rate; qual <- raw[[nu]]$qual; set <- raw[[nu]]$set
    vr <- grown & is.finite(rate) & rate >= 0
    vq <- grown & is.finite(qual) & qual >= 0

    blk_rate  <- block_sum(ifelse(vr, rate * area, 0), FACTOR)
    blk_qnum  <- block_sum(ifelse(vq, qual * area, 0), FACTOR)
    blk_qden  <- block_sum(ifelse(vq, area, 0), FACTOR)
    blk_gate  <- lapply(QUALGATES, function(q)
      block_sum(ifelse(vq & qual < q, area, 0), FACTOR))
    set_codes <- sort(unique(as.vector(set[is.finite(set) & set >= 0])))
    blk_set <- lapply(set_codes, function(s)
      block_sum(ifelse(is.finite(set) & set == s, area, 0), FACTOR))

    den  <- pmax(group_sum(blk_area, gid, ng), 1)
    tab <- data.frame(
      code     = codes,
      name     = ifelse(as.character(codes) %in% names(CNAME),
                        CNAME[as.character(codes)], as.character(codes)),
      area_Mha = group_sum(blk_area, gid, ng) / 1e6,
      rate     = group_sum(blk_rate, gid, ng) / den,
      mass_Mt  = group_sum(blk_rate, gid, ng) / 1e9,
      qual     = group_sum(blk_qnum, gid, ng) /
                   pmax(group_sum(blk_qden, gid, ng), 1),
      stringsAsFactors = FALSE)
    for (i in seq_along(QUALGATES))
      tab[[sprintf("qual_lt%.2f", QUALGATES[i])]] <-
        group_sum(blk_gate[[i]], gid, ng) / den
    ss <- vapply(blk_set, group_sum, numeric(ng), gid = gid, ng = ng)
    colnames(ss) <- set_codes
    tab <- cbind(tab, ss / den)
    sc <- as.character(set_codes)
    tab$set_own <- rowSums(ss[, intersect(sc, as.character(1:9)),
                              drop = FALSE], na.rm = TRUE) / den
    tab$set_fill <- rowSums(ss[, intersect(sc, c("10", "11")),
                               drop = FALSE], na.rm = TRUE) / den
    tabs[[nu]] <- tab
    write.csv(tab, file.path(OUT_DIR, sprintf("qual_set_%s_%s.csv", crop, nu)),
              row.names = FALSE)

    # ------------------------------------------------------------- report
    glob <- colSums(ss) / max(sum(ss), 1)
    lab <- paste0(names(glob), "=", LEGENDS[[nu]][names(glob)], ":",
                  sprintf("%.0f%%", 100 * glob))
    cat(sprintf("%s %s | crop area by source set: %s\n", crop, nu,
                paste(lab[glob > 0.001], collapse = " ")))
    cat(sprintf("   qual (area-weighted) %.3f | area with qual below %s\n",
      sum(tab$qual * tab$area_Mha) / max(sum(tab$area_Mha), 1e-9),
      paste(sprintf("%s: %.0f%%", sprintf("%.2f", QUALGATES),
        100 * vapply(sprintf("qual_lt%.2f", QUALGATES),
                     function(v) sum(tab[[v]] * tab$area_Mha) /
                       max(sum(tab$area_Mha), 1e-9), numeric(1))),
        collapse = " | ")))

    ord <- which(big)[order(tab$rate[big])]
    pk <- tab[ord[seq_len(min(NLOW, length(ord)))], ]
    dom <- set_codes[apply(ss[ord[seq_len(min(NLOW, length(ord)))], ,
                              drop = FALSE], 1, which.max)]
    cat(sprintf("   %d countries with the lowest mean rate (major crop",
                nrow(pk)))
    cat(sprintf(" countries: top %.0f%% of area, >=%.2f Mha each):\n    ",
                100 * TOPFRAC, MINAREA_HA / 1e6))
    cat(paste(sprintf(
      "%s rate %.1f qual %.2f own %.0f%% fill %.0f%% set %s%s",
      pk$name, pk$rate, pk$qual, 100 * pk$set_own, 100 * pk$set_fill,
      dom, ifelse(below_min(pk$rate), "*", " ")), collapse = "\n    "))
    cat("\n")

    # rule comparison: rate floor vs qual gate
    if (sum(big) > 10) {
      byrate <- big & below_min(tab$rate)
      cat(sprintf("   flags over %d countries: rate<%s -> %d |",
                  sum(big), if (is.na(MINMEAN)) "none" else sprintf("%g", MINMEAN),
                  sum(byrate)))
      for (q in QUALGATES) {
        byq <- big & tab[[sprintf("qual_lt%.2f", q)]] > 0.5
        cat(sprintf(" qual<%.2f on >50%% of area -> %d (overlap %d) |", q,
                    sum(byq), sum(byrate & byq)))
      }
      byfill <- big & tab$set_fill > 0.5
      cat(sprintf(" >50%% of area from NPKGRIDS own fills -> %d (overlap %d)\n",
                  sum(byfill), sum(byrate & byfill)))
      cat(sprintf("   spearman(rate, qual) = %.2f\n",
        suppressWarnings(cor(tab$rate[big], tab$qual[big],
                             method = "spearman"))))
    } else {
      cat("\n")
    }
    rm(rate, qual, set, blk_set, ss); gc(verbose = FALSE)
  }

  # ------------------------------------------------------------- scatter PDF
  # One panel per selected nutrient. Every admin unit of the country mask goes
  # in (the mask is FAO-style: disputed / sub-national units such as
  # Jammu-Kashmir are separate codes and legitimately appear).
  pdf(file.path(OUT_DIR, sprintf("qual_vs_rate_%s.pdf", crop)),
      width = if (length(NSEL) == 1) 7 else 3.9 * length(NSEL), height = 4.8)
  # xpd: labels may run into the margins instead of being cut off at the box.
  # mar[1] must hold ticks + xlab + one subtitle line (see the mtext below).
  opar <- par(mfrow = c(1, length(NSEL)), mar = c(5.6, 4.3, 2.4, 1), xpd = TRUE)
  for (nu in NSEL) {
    t <- tabs[[nu]]
    has <- t$area_Mha * 1e6 >= PLOTMIN_HA
    d   <- t[has & is.finite(t$qual), ]           # NA qual cannot be plotted
    nNoQual <- sum(has & !is.finite(t$qual))
    pos <- d[is.finite(d$rate) & d$rate > 0, ]
    zer <- d[!(is.finite(d$rate) & d$rate > 0), ] # rate 0 / NA -> rate axis
    xlb <- sprintf("0.05 deg CROPGRIDS area-weighted mean %s rate (kg/ha, log)", nu)
    ylb <- "0.05 deg CROPGRIDS area-weighted qual (-)"
    mnl <- sprintf("%s %s: NPKGRIDS qual vs mean rate per admin unit", crop, nu)
    if (!nrow(d)) {
      plot.new()
      plot.window(xlim = c(1, 100), ylim = c(0, 1), log = "x")
      title(main = mnl, xlab = xlb, ylab = ylb)
      text(1, 0.5, sprintf("no admin unit with %s area and a finite qual", crop),
           adj = 0)
      next
    }
    xr  <- if (nrow(pos)) range(pos$rate) else c(1, 100)
    xlo <- xr[1] / 4; xhi <- xr[2] * 4            # xlo = the "rate 0" position
    shr <- sqrt(pmax(d$area_Mha, 0) / max(d$area_Mha, 1e-12))   # 0..1 area share
    # adjustcolor() takes only ONE colour + ONE alpha per call -> elementwise
    dcol <- vapply(seq_len(nrow(d)), function(i)
      adjustcolor(if (d$set_fill[i] > 0.5) "red" else "black",
                  alpha.f = 0.95 - 0.6 * shr[i]), character(1))
    dcex <- 0.55 + 1.9 * shr                      # large = big and pale
    d$x  <- ifelse(is.finite(d$rate) & d$rate > 0, d$rate, xlo)
    plot(NA, xlim = c(xlo, xhi), ylim = c(0, 1), log = "x", xlab = xlb,
         ylab = ylb, main = mnl)
    # own subtitle line: plot(sub = ) anchors at the bottom of the FIGURE and is
    # cut off there, mtext puts it on a margin line that mar[1] actually reserves
    mtext(sprintf("%d admin units, %d with rate 0/NA on the axis, %d without qual",
                  nrow(d), nrow(zer), nNoQual),
          side = 1, line = 4.9, cex = 0.6, col = "grey25")
    if (nrow(zer)) {                              # the zero-rate axis
      segments(xlo, par("usr")[3], xlo, par("usr")[4],
               col = adjustcolor("grey40", alpha.f = 0.5), lwd = 3)
      text(xlo, par("usr")[3], "0", pos = 1, cex = 0.8, font = 3, col = "grey25")
    }
    if (!is.na(MINMEAN) && MINMEAN > xlo && MINMEAN < xhi) abline(v = MINMEAN, col = 2, lty = 2)
    for (q in QUALGATES) if (q > 0 && q < 1) abline(h = q, col = 4, lty = 3)
    # drawn largest first: units with identical rate AND qual (same source
    # statistics, or filled from the same neighbour) stay visible because the
    # small ones end up on top, dark and small, over the pale large ones
    ord <- order(d$area_Mha, decreasing = TRUE)
    for (i in ord) points(d$x[i], d$qual[i], pch = 16, cex = dcex[i], col = dcol[i])
    lg <- legend("topright", bty = "o", bg = adjustcolor("white", alpha.f = 0.65),
           box.col = adjustcolor("grey50", alpha.f = 0.65),
           pch = c(16, 16, NA, NA), lty = c(NA, NA, 2, 3), lwd = c(1, 1, 1, 1),
           col = c(1, 2, 2, 4), pt.cex = c(1.1, 1.1, 1, 1), cex = 0.65,
           legend = c("<= 50% from NPKGRIDS own fills",
                      ">50% of area from NPKGRIDS own fills (set 10/11)",
                      sprintf("suspect threshold %s kg/ha",
                               if (is.na(MINMEAN)) "none" else sprintf("%g", MINMEAN)),
                      paste("qual gates", paste(QUALGATES, collapse = "/"))))
    # Labels: the red units (>50 % from NPKGRIDS' own fills) and the ones on the
    # rate axis (rate 0/NA) are ALWAYS labelled -- they are the reason this plot
    # exists. Below-floor countries are labelled too, largest area first, up to
    # MAXLAB. A low qual alone is NOT a labelling criterion: with 180 admin
    # units it would flood the panel, and the qual distribution is readable from
    # the point cloud and the CSVs.
    must <- d$set_fill > 0.5 | !is.finite(d$rate) | d$rate <= 0
    more <- below_min(d$rate) & !must
    li   <- c(ord[must[ord]],
              if (MAXLAB > 0) head(ord[more[ord]], MAXLAB) else ord[more[ord]])
    if (length(li))
      place_labels(d$x[li], d$qual[li],
                   pdf_safe(ifelse(is.na(d$name[li]), paste0("mask ", d$code[li]),
                                   d$name[li])), cex = LABCEX,
                   col = ifelse(d$set_fill[li] > 0.5, 2, 1),
                   # dot radius in inches: pch 16 has side cex * pt points
                   pts = data.frame(x = d$x, y = d$qual, rad = 0.085 * dcex),
                   obstacles = data.frame(x0 = lg$rect$left,
                                          x1 = lg$rect$left + lg$rect$w,
                                          y0 = lg$rect$top - lg$rect$h,
                                          y1 = lg$rect$top))
  }
  par(opar)
  dev.off()
}

cat("\nPer-country tables and plots written to", sQuote(OUT_DIR), "\n")
cat("* = below the suspect threshold (tools/identify_too_low.R, this example:",
    if (is.na(MINMEAN)) "none named" else sprintf("%g", MINMEAN),
    "kg/ha, named for wheat only); red points = >50% of the crop area in that",
    "unit comes from NPKGRIDS' own gap-fills (set 10/11 - omitted as level 3);",
    "units on the left rate axis have a mean rate of 0 or NA.",
    "None of these markers removes a value from the product.\n")

# aggregate all warnings of this run by message (Rscript exits before an
# interactive warnings() call could be made)
w <- warnings()
if (length(w)) {
  cat("\nwarnings, aggregated by message:\n")
  tb <- sort(table(vapply(w, function(x) as.character(x[[1]]), character(1))),
             decreasing = TRUE)
  for (i in seq_along(tb))
    cat(sprintf("%5d x %s\n", as.integer(tb[i]), names(tb)[i]))
}
