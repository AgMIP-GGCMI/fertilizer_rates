# ============================================================================
# diagnostics_png_cli.R
# ============================================================================
# Shared logic of the per-round capture wrappers (tools/render_isimip3b_diagnostics_png.R and
# tools/render_isimip4_diagnostics_png.R).
# Defines run_diagnostics_png_cli() without side effects at source time. It is
# kept apart from tools/diagnostics_png_harness.R because it sources a round's
# settings and functions files into globalenv() and stops the script on bad
# arguments; the harness is sourced by the regression tests and instrumented
# by the coverage scripts, which must not run those side effects.
# ============================================================================

# Runs one capture command. Drops --both-methods from the command-line arguments,
# stops with `usage` unless the number of remaining arguments is between min_args
# and max_args, sources settings_file into globalenv(), sets the variable named
# methods_var to c("relative", "lambda") when --both-methods was given, sources
# functions_files and the harness, then calls render(args) with the remaining
# arguments. Run from the repo root.
run_diagnostics_png_cli <- function(usage, min_args, max_args = Inf,
                                    settings_file, functions_files,
                                    methods_var, render) {
  args <- commandArgs(trailingOnly = TRUE)
  both_methods <- "--both-methods" %in% args
  args <- args[args != "--both-methods"]
  if (length(args) < min_args || length(args) > max_args) stop(usage, call. = FALSE)

  source(settings_file, local = globalenv())
  if (both_methods) assign(methods_var, c("relative", "lambda"), envir = globalenv())
  for (f in functions_files) source(f, local = globalenv())
  source("tools/diagnostics_png_harness.R", local = globalenv())

  render(args)
}
