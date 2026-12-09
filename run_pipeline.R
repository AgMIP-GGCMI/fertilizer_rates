# ============================================================================
# End-to-end pipeline: NPKGRIDS/CROPGRIDS raw data -> gap-filled 0.5 deg
# N-fertilizer application rates for GGCMI phase 4
# ============================================================================
#
# Stages (each also runnable on its own via source()):
#   download   figshare fetch of NPKGRIDS (rates) + CROPGRIDS (areas,
#              country mask); existing files are checksum-verified skips.
#   aggregate  0.05 deg -> 0.5 deg area-weighted mean per crop.
#   identify   tools/identify_too_low.R: per-crop quality report and the low
#              populations that look suspect (GAP_DIR/suspects.rds). Reported
#              only - no product value depends on this stage.
#   gapfill    gapfill_npkgrids_0p5deg.R, in the product's two steps: omit low
#              quality (self-fill-only cells -> gapfill_level 3) and gap-fill
#              every cell without an own value with the national (level 1) or
#              global (level 2) mean. Every data-backed value is kept.
#   check      tools/check_npkgrids_aggregation.R: per-crop report PDF.
#   report     tools/report_npkgrids_product.R: final product report
#              (quality overview, per-crop reasons and suspect low rates, final
#              vs original product) -> REPORT_DIR.
#
# All paths, crops and thresholds come from npkgrids_pipeline_settings.R.
#
# Run (outside the sandbox, from the repository root):
#   source("run_pipeline.R")
# Skip stages by setting RUN_* to FALSE below.
# ============================================================================

# ---- stage switches ----------------------------------------------------------
RUN_DOWNLOAD  <- TRUE    # figshare downloads (skips complete files)
RUN_AGGREGATE <- TRUE    # 0.05 -> 0.5 deg aggregation
RUN_IDENTIFY  <- TRUE     # per-crop quality report + suspect low populations
RUN_GAPFILL   <- TRUE     # omit low quality + gap filling
RUN_CHECK     <- TRUE     # verification report
RUN_REPORT    <- TRUE     # final product report (quality / reasons / comparison)

# Settings are pure definitions + Sys.getenv(), safe to read here.
.np_cfg <- "npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg)) .np_cfg <- "../npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg))
  stop("npkgrids_pipeline_settings.R not found - run from the repository root")
source(.np_cfg)

# Each stage is sourced into its own environment: the download scripts clear
# the workspace on purpose, and stages only communicate through files on disk.
run_stage <- function(script) {
  cat("\n#### #### #### #### #### #### #### #### #### #### #### #### #### ####\n")
  cat("## pipeline stage:", script, "\n")
  cat("#### #### #### #### #### #### #### #### #### #### #### #### #### ####\n")
  source(script, local = new.env(parent = globalenv()))
}

if (isTRUE(RUN_DOWNLOAD)) {
  run_stage("download_nguyen_2024_npkgrids.R")     # NPKGRIDS rates
  run_stage("download_tang_2024_CROPGRIDS.R")      # CROPGRIDS areas + mask
}
if (isTRUE(RUN_AGGREGATE)) run_stage("aggregate_npkgrids_0p5deg.R")
if (isTRUE(RUN_IDENTIFY))  run_stage("tools/identify_too_low.R")
if (isTRUE(RUN_GAPFILL))   run_stage("gapfill_npkgrids_0p5deg.R")
if (isTRUE(RUN_CHECK))     run_stage("tools/check_npkgrids_aggregation.R")
if (isTRUE(RUN_REPORT))    run_stage("tools/report_npkgrids_product.R")

cat("\nPipeline finished. Products in the GAP_DIR set in",
    "npkgrids_pipeline_settings.R (NPKGRIDS_GAP_DIR).\n")
