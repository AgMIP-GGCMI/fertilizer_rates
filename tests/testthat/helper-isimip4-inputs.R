# The ISIMIP4 input files a maize-style test needs for the given runs (a
# subset of isimip4_runs): the crop's NPKGRIDS and CROPGRIDS files, the anchor
# file every run reads, and each run's time-series and template files. Paths
# are relative to the repo root, so call it from there. Slow tests skip when
# any is missing. Lives here, not in tests/testthat-slow/setup.R, because covr
# does not source setup.R; setup.R sources it for the slow suite.
isimip4_input_files <- function(crop, runs) {
  npk_name <- ggcmi_crop_to_inputcrop[[crop]]
  c(file.path(isimip4_npkgrids_path, sprintf(isimip4_npkgrids_file_pattern, npk_name)),
    file.path(isimip4_cropgrids_path, sprintf(isimip4_cropgrids_file_pattern, npk_name)),
    file.path(isimip4_ts_roots[[isimip4_anchor$root]], isimip4_anchor$file),
    unlist(lapply(runs, function(run) {
      file.path(isimip4_ts_roots[[run$root]], c(vapply(run$inputs, function(x) x$file, ""),
                                                vapply(run$outputs, function(x) x$template, "")))
    })))
}
