#!/usr/bin/env Rscript
# ============================================================================
# render_isimip3b_diagnostics_png.R
# ============================================================================
# CLI wrapper around render_diagnostics_to_png(). The argument handling and the
# sourcing of the settings, functions, and harness files are in
# run_diagnostics_png_cli() (tools/diagnostics_png_cli.R); see
# tools/diagnostics_png_harness.R for the shadowing logic.
# Renders with whatever `scaling_methods` the settings file sets (lambda only in
# production). With --both-methods it sets scaling_methods to c("relative", "lambda"),
# the regression test's configuration; without it, the output won't match the test's
# snapshots page for page.
#
# Usage:
#   Rscript tools/render_isimip3b_diagnostics_png.R [--both-methods] <png_output_dir> <crop> <scenario> [<iam>] [<gcm>]
# ============================================================================

source("tools/diagnostics_png_cli.R")

run_diagnostics_png_cli(
  usage = "Usage: Rscript tools/render_isimip3b_diagnostics_png.R [--both-methods] <png_output_dir> <crop> <scenario> [<iam>] [<gcm>]",
  min_args = 3,
  settings_file = "fertilizer_scaling_isimip3b_settings.R",
  functions_files = c("fertilizer_scaling_common_functions.R", "fertilizer_scaling_isimip3b_functions.R"),
  methods_var = "scaling_methods",
  render = function(args) {
    render_diagnostics_to_png(
      png_output_dir = args[1],
      crop = args[2],
      scenario = args[3],
      iam = if (length(args) >= 4) args[4] else NULL,
      gcm = if (length(args) >= 5) args[5] else NULL
    )
  }
)
