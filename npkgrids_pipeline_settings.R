# ============================================================================
# Shared Settings for the NPKGRIDS -> GGCMI phase-4 N-fertilizer pipeline
# ============================================================================
# Sourced fresh by every step of the pipeline:
#   download_nguyen_2024_npkgrids.R      download: raw NPKGRIDS
#   download_tang_2024_CROPGRIDS.R       download: raw CROPGRIDS
#   aggregate_npkgrids_0p5deg.R          0.05 deg -> 0.5 deg aggregation
#   tools/identify_too_low.R             flag suspect too-low rates (report only)
#   gapfill_npkgrids_0p5deg.R            omit low quality + gap filling
#   tools/check_npkgrids_aggregation.R   verification report
#   tools/report_npkgrids_product.R      final product report
#   tools/diag_box.R, tools/diag_qual_set.R  extra diagnostics
#
# Edit paths / crops / thresholds HERE and the whole pipeline follows.
# Every path can also be overridden through the environment (e.g. via
# .Renviron) without editing this file. Only assignments and Sys.getenv() -
# no side effects - so every step sources it fresh and a stale variable can
# never survive in a long-lived R session. At the end it sources
# npkgrids_common_functions.R, so reading the settings also gives a step the
# shared grid, mask and hand-off helpers (definitions only, likewise).
# ============================================================================

# ----------------------------------------------------------------------------
# Data locations
# ----------------------------------------------------------------------------
# raw downloads (figshare archives, see the two download_* scripts)
NPKGRIDS_DIR <- Sys.getenv("NPKGRIDS_RAW_DIR",
  "/p/projects/lpjml/raw_data/nguyen_2024_npkgrids")
CROPGRIDS_DIR <- Sys.getenv("CROPGRIDS_RAW_DIR",
  "/p/projects/lpjml/raw_data/tang_2024_CROPGRIDS")
# processed products
AGG_DIR <- Sys.getenv("NPKGRIDS_AGG_DIR",
  "/p/projects/macmit/data/GGCMI/phase4/fertilizer/aggregate_0p5deg")
GAP_DIR <- Sys.getenv("NPKGRIDS_GAP_DIR",
  "/p/projects/macmit/data/GGCMI/phase4/fertilizer/gapfill_0p5deg")
# verification plots (check_npkgrids_aggregation.R) and quality-flag report
# (diag_qual_set.R)
PLOT_DIR <- Sys.getenv("NPKGRIDS_PLOT_DIR",
  file.path(dirname(AGG_DIR), "plots"))
QUALSET_DIR <- Sys.getenv("NPKGRIDS_QUALSET_DIR",
  "/p/projects/macmit/data/GGCMI/phase4/fertilizer/qual_set_diag")
# final product report (report_npkgrids_product.R)
REPORT_DIR <- Sys.getenv("NPKGRIDS_REPORT_DIR",
  file.path(dirname(AGG_DIR), "report"))
# machine-readable stage hand-offs (written to GAP_DIR next to the products):
# quality_summary.rds   by tools/identify_too_low.R (per-crop quality + spread)
# suspects.rds          by tools/identify_too_low.R (suspect low populations)
# gapfill_summary.rds   by gapfill_npkgrids_0p5deg.R (per-crop fill reasons)
# read together by tools/report_npkgrids_product.R (final report)
# Each is rewritten in full by its stage and carries the settings stamp of
# npkgrids_common_functions.R, so a report never reads a superseded run's
# figures without being told.
QUALITY_SUMMARY_FILE <- file.path(GAP_DIR, "quality_summary.rds")
GAPFILL_SUMMARY_FILE <- file.path(GAP_DIR, "gapfill_summary.rds")
# cache of the 0.5 deg modal country-code grid that npk_country_mask() builds
# from the CROPGRIDS Countries_<year>.nc file (shared: gap-fill, verification,
# diagnostics)
COUNTRY_MASK_FILE <- file.path(GAP_DIR, "country_mask_0p5deg.rds")
# cache of the country code -> name list that the CROPGRIDS mask file carries
# (tools/country_names.R reads it from there and writes it here)
COUNTRY_CODES_FILE <- file.path(GAP_DIR, "country_codes.csv")

# ----------------------------------------------------------------------------
# Product definition
# ----------------------------------------------------------------------------
NUTRIENT  <- "N"          # the product is N-only; P2O5/K2O are out of scope
NUTRIENTS <- c("N")       # nutrients to aggregate (only N is consumed below)
# CROPGRIDS weight variable ("harvarea" | "croparea"). Honoured by every stage:
# it names the weight read from the raw files, the area variable each output
# file writes, and the name every reader asks for.
WEIGHT_VAR <- "harvarea"
AGG_FACTOR <- 10          # native 0.05 deg -> 0.5 deg
REFYEAR  <- 2020          # NPKGRIDS / CROPGRIDS vintage
# netCDF _FillValue for the written files. 1e+20 is the ISIMIP convention, so the
# product keeps it whatever the choice for intermediate files.
MISSVAL  <- 1e+20

# Crops to process. Presets: "ggcmi" (the default; the 13 NPKGRIDS crop layers
# behind the 15 GGCMI crops - swh/wwh both read 'wheat', ri1/ri2 both 'rice')
# or "all" (every crop available); or a character vector of crop names.
GGCMI_CROPS <- c("wheat", "maize", "rice", "soybean", "millet", "sorghum",
                 "pea", "sugarbeet", "cassava", "rapeseed", "sunflower",
                 "groundnut", "sugarcane")
CROPS <- "ggcmi"

# ----------------------------------------------------------------------------
# Steps 1+2: quality omission and too-low SUSPECT identification
# ----------------------------------------------------------------------------
# Product logic in two steps (implemented in gapfill_npkgrids_0p5deg.R,
# documentation in the README):
#   1. omit low quality      - only data-backed native cells (Nset 1-9) are
#                              used; cells whose NPKGRIDS rate rests only on
#                              its own gap-fills (Nset 10/11) carry no own
#                              information, so they are omitted
#                              (gapfill_level 3) and get our own fill.
#   2. gapfill               - every other cell without an own value gets the
#                              national mean (level 1) or the global mean
#                              (level 2); a country fills from its own
#                              data-backed cells whenever it has any.
# Every data-backed value NPKGRIDS reports therefore stands in the product.
# Values that are LOW ENOUGH TO BE SUSPECT are identified separately, by
# tools/identify_too_low.R, and REPORTED only (see SUSPECT_ below): NPKGRIDS
# gives no way to tell a genuinely low-input population from an artefact of
# spatialized national statistics, and the only replacement available (a
# national or global mean) is demonstrably wrong for the place it would be put
# in, so the product keeps the measured value and the report names the area we
# would not vouch for.
#
# Suspect identification of tools/identify_too_low.R: a general low-end test -
# no fixed candidate threshold. A low population is named SUSPECT when it is
# both SEPARATED and STATISTICALLY EXTREME on the crop's own data-backed rates:
# 1. separation: the rates are binned into SUSPECT_GAP_BIN kg/ha bins, and the
#    lower edge of the first band of SUSPECT_GAP_BINS consecutive near-empty bins
#    (every bin holding < SUSPECT_GAP_SHARE of the crop's data-backed area)
#    separates a real pile below (>= SUSPECT_TAIL_SHARE of the area under the
#    band) from the main distribution (>= SUSPECT_BODY_SHARE above it). A crop
#    whose area rises continuously from zero has no separated low pile and gets
#    no threshold - crops with very low inputs across the board (N fixers) land
#    there by evidence, not by special-casing.
# 2. extremity: that candidate must lie below a robust lower fence
#    fence = exp(Q1 - SUSPECT_FENCE_K * (Q3 - Q1)) of the AREA-WEIGHTED log rates
#    (Tukey). A valley alone only proves a second population exists; such a
#    population can be large and still be real (genuine low-input management),
#    so anything reaching up to the fence is not named, however separated it is.
# Neither test bounds how much area the named population holds - a threshold
# rule fixes a position, not a mass - so the share it covers is reported as a
# number rather than held to an assumed outlier rate.
# SUSPECT_TAIL_RATE [kg N/ha] is the descriptive tail metric reported for
# every crop. What the analysis identifies goes to SUSPECT_FILE and is read by
# no other stage: it changes the report, never the product.
SUSPECT_IDENTIFY <- TRUE
SUSPECT_TAIL_RATE <- 5
SUSPECT_TAIL_SHARE <- 0.05
SUSPECT_GAP_BIN <- 5
SUSPECT_GAP_SHARE <- 0.005
SUSPECT_GAP_BINS <- 1
SUSPECT_BODY_SHARE <- 0.5
# Tukey multiplier for the lower fence of test 2; larger = more tolerant of
# separated low piles (only 0 disables the fence, i.e. test 1 alone).
SUSPECT_FENCE_K <- 1.5
SUSPECT_FILE <- file.path(GAP_DIR, "suspects.rds")

# ----------------------------------------------------------------------------
# Shared helper functions (grid blocks, axis alignment, country mask, weighted
# statistics, input-file discovery, stage hand-offs). Definitions only, so
# sourcing them runs nothing; they read the variables above when CALLED.
# ----------------------------------------------------------------------------
.np_common <- "npkgrids_common_functions.R"
if (exists(".np_cfg") && nzchar(.np_cfg <- as.character(get(".np_cfg"))))
  .np_common <- file.path(dirname(.np_cfg), "npkgrids_common_functions.R")
if (!file.exists(.np_common)) .np_common <- "npkgrids_common_functions.R"
if (!file.exists(.np_common)) .np_common <- "../npkgrids_common_functions.R"
if (!file.exists(.np_common))
  stop("npkgrids_common_functions.R not found next to ",
       "npkgrids_pipeline_settings.R - the repository checkout is incomplete")
source(.np_common)
