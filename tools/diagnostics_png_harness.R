# ============================================================================
# diagnostics_png_harness.R
# ============================================================================
# Pure function library for the PNG verification harness. Defines
# with_pdf_png_shadow(), render_diagnostics_to_png() (ISIMIP3b) and
# render_isimip4_diagnostics_to_png() (ISIMIP4) without side effects at source
# time, so it can be sourced from both the CLI wrappers (via tools/diagnostics_png_cli.R)
# and from the testthat regression tests.
#
# with_pdf_png_shadow() shadows grDevices::pdf with a cairo-backed png() so each
# diagnostic "page" becomes a byte-comparable PNG, then runs its code.
# render_diagnostics_to_png() uses it to invoke main_isimip3b() directly, and
# render_isimip4_diagnostics_to_png() to invoke main_isimip4(). Callers must
# have already sourced the settings and functions files of the round they
# render (fertilizer_scaling_isimip3b_settings.R, fertilizer_scaling_common_functions.R and
# fertilizer_scaling_isimip3b_functions.R, or fertilizer_scaling_isimip4_settings.R,
# fertilizer_scaling_common_functions.R and fertilizer_scaling_isimip4_functions.R) into globalenv() (testthat setup.R
# does both rounds; run_diagnostics_png_cli() does the files of the round it captures, for the
# tools/render_isimip3b_diagnostics_png.R and tools/render_isimip4_diagnostics_png.R wrappers).
#
# Cairo + renv-pinned R + pinned Debian cairo/png packages make output
# byte-identical inside the devcontainer.
#
# Both render functions also redirect their output base path (output_base_path,
# or isimip4_output_base_path for ISIMIP4) into <png_output_dir>/nc-outputs for
# the duration of the call, so all of main_isimip3b()'s and main_isimip4()'s filesystem
# outputs are contained inside png_output_dir.
# ============================================================================

.HARNESS_PNG_DPI <- 100

# Evaluates `code` (lazily, so it runs after the shadow is installed) with
# pdf() shadowed by a cairo png() device writing into png_output_dir, and
# removes the shadow afterwards. Shared by both drivers.
with_pdf_png_shadow <- function(png_output_dir, code) {
  # The pdf shadow must live in globalenv() because plot_diagnostics's
  # unqualified `pdf(...)` call is looked up via its definition environment
  # (globalenv, since fertilizer_scaling_common_functions.R is sourced there). A
  # `local({...})` wrapper would be invisible to the lookup. The shadow is
  # a closure over png_output_dir; the assignment into globalenv is
  # load-bearing, but the closure itself captures from this function's frame.
  #
  # This function is NOT reentrant. Do not call it recursively or from
  # parallel tests in the same R session — the on.exit cleanup rm()s the
  # globalenv shadow, which would remove an outer call's shadow partway
  # through its `code`.
  on.exit({
    if (exists("pdf", envir = globalenv(), inherits = FALSE)) {
      rm("pdf", envir = globalenv())
    }
  }, add = TRUE)

  assign("pdf",
    function(file, width = 7, height = 7, ...) {
      base <- sub("\\.pdf$", "", basename(file))
      pattern <- file.path(png_output_dir, paste0(base, "-%03d.png"))
      grDevices::png(filename = pattern,
                     width = round(width * .HARNESS_PNG_DPI),
                     height = round(height * .HARNESS_PNG_DPI),
                     type = "cairo",
                     res = .HARNESS_PNG_DPI)
    },
    envir = globalenv())

  force(code)
}

render_diagnostics_to_png <- function(png_output_dir, crop, scenario,
                                      iam = NULL, gcm = NULL) {
  dir.create(png_output_dir, showWarnings = FALSE, recursive = TRUE)

  # Redirect NetCDF outputs into a `nc-outputs/` subdir of png_output_dir so
  # the harness's filesystem footprint is contained. Tests that need to
  # compare against baseline NetCDFs read from this location.
  #
  # The shadow target is environment(main_isimip3b), not globalenv(), because
  # fertilizer_scaling_isimip3b_settings.R defines output_base_path in the same env
  # main_isimip3b() was sourced into -- globalenv under testthat::test_dir, but
  # covr's private env under covr::file_coverage. Assigning to globalenv()
  # under covr would be hidden by the covr-env binding when main_isimip3b() looks
  # output_base_path up lexically, and main_isimip3b() would write to the original
  # FERT_OUTPUT_BASE_PATH instead of the test's tempdir.
  target_env <- environment(main_isimip3b)
  orig_output_base_path <- output_base_path
  nc_dir <- file.path(png_output_dir, "nc-outputs")
  dir.create(nc_dir, showWarnings = FALSE, recursive = TRUE)
  assign("output_base_path", nc_dir, envir = target_env)
  on.exit({
    assign("output_base_path", orig_output_base_path, envir = target_env)
  }, add = TRUE)

  with_pdf_png_shadow(png_output_dir, main_isimip3b(crop, scenario, iam = iam, gcm = gcm))
}

# Like render_diagnostics_to_png(), for main_isimip4(crop, run_name). The
# redirect target is environment(main_isimip4) for the same reason as
# environment(main_isimip3b) above: it is where isimip4_output_base_path is bound for
# main_isimip4(), which under covr is not globalenv(). The outputs land in
# <png_output_dir>/nc-outputs/isimip<root>/, the diagnostics PDFs (as PNGs)
# in png_output_dir.
render_isimip4_diagnostics_to_png <- function(png_output_dir, crop, run_name) {
  dir.create(png_output_dir, showWarnings = FALSE, recursive = TRUE)

  target_env <- environment(main_isimip4)
  orig_output_base_path <- get("isimip4_output_base_path", envir = target_env)
  nc_dir <- file.path(png_output_dir, "nc-outputs")
  dir.create(nc_dir, showWarnings = FALSE, recursive = TRUE)
  assign("isimip4_output_base_path", nc_dir, envir = target_env)
  on.exit({
    assign("isimip4_output_base_path", orig_output_base_path, envir = target_env)
  }, add = TRUE)

  with_pdf_png_shadow(png_output_dir, main_isimip4(crop, run_name))
}
