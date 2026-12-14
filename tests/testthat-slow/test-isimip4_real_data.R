# Real-data checks for the ISIMIP4 pipeline (see DEVELOPMENT.md for inputs).
# The first test checks the maize base map and skips when the gap-filled
# NPKGRIDS product isn't available. The second also skips when any ISIMIP4a/4b time-series or
# template file is missing. It runs main_isimip4() for maize on all four runs and checks that the outputs
# agree with each other (4a and 4b histsoc match; fixed-soc files are slices
# of histsoc; splitting 4b into histsoc and a future changes nothing), that the
# diagnostics PDFs exist, that lambda doesn't jump by more than 50 kg N/ha
# between 2021 and 2022, and that the national fill leaves no NA on land: every
# delivered file carries a fill_flag beside its rates, and cells whose series
# stops before 2100 hold that year's national mean instead of going NA.

test_that("maize gap-filled base map matches its product file and has the ISIMIP grid", {
  # The settings' input paths default to ./data/..., relative to the repo root.
  withr::local_dir(testthat::test_path("..", ".."))
  gf_maize <- file.path(isimip4_gapfilled_path, sprintf(isimip4_gapfilled_file_pattern, "maize"))
  skip_if_not(file.exists(gf_maize), "gap-filled NPKGRIDS product not available")
  base <- load_gapfilled_base_rate(gf_maize)
  expect_equal(dim(base$data), c(720L, 360L))
  expect_equal(base$lon, seq(-179.75, 179.75, by = 0.5))
  expect_equal(base$lat, seq(-89.75, 89.75, by = 0.5))

  nc <- ncdf4::nc_open(gf_maize)
  rate <- ncdf4::ncvar_get(nc, "Nrate")
  area <- ncdf4::ncvar_get(nc, "harvarea")
  ncdf4::nc_close(nc)
  # The loader reads the file through, applying only its NA/0 masks.
  rate[!is.finite(rate) | rate <= 0] <- NA
  area[!is.finite(area) | area < 0] <- 0
  expect_identical(base$data, rate)
  expect_equal(base$weight, area)
  # Harvested-area-weighted mean rate in a plausible range for maize:
  # catches unit or scale mistakes in the product file.
  has <- is.finite(base$data) & base$weight > 0
  mean_rate <- sum(base$data[has] * base$weight[has]) / sum(base$weight[has])
  expect_gt(mean_rate, 0)
  expect_lt(mean_rate, 300)
})

# The 50 kg N/ha limit was agreed in GitHub issues #7 and #8: larger jumps
# would call for a phase-in, so don't raise it to make the test pass. `keep`,
# when given, restricts the comparison to those cells.
expect_no_large_boundary_jumps <- function(hist_2021, fut_2022, lon, lat, label, limit = 50,
                                           keep = NULL) {
  if (!is.null(keep)) {
    hist_2021[!keep] <- NA
    fut_2022[!keep] <- NA
  }
  d <- abs(fut_2022 - hist_2021)
  bad <- which(is.finite(d) & d > limit, arr.ind = TRUE)
  worst <- head(bad[order(-d[bad]), , drop = FALSE], 5)
  expect(nrow(bad) == 0, sprintf(
    "%s: %d cells change by more than %g kg N/ha from 2021 to 2022 (max %.1f); worst at lon/lat %s",
    label, nrow(bad), limit, if (nrow(bad)) max(d[bad]) else 0,
    paste(sprintf("(%.2f, %.2f)", lon[worst[, 1]], lat[worst[, 2]]), collapse = ", ")))
}

# Cell-wise comparison: identical NA pattern, and the largest absolute difference
# over finite cells at most tol times the largest magnitude of expected. (A mean
# relative tolerance, as in expect_equal(), would let a few wrong cells pass.)
# Compares values only, ignoring dim attributes added by ncdf4.
expect_cells_close <- function(actual, expected, tol, label) {
  a <- as.vector(actual); b <- as.vector(expected)
  same_shape <- identical(as.integer(dim(actual)), as.integer(dim(expected)))
  same_na <- identical(is.na(a), is.na(b))
  ok <- is.finite(a) & is.finite(b)
  max_abs <- if (any(ok)) max(abs(a[ok] - b[ok])) else 0
  max_ref <- if (any(ok)) max(abs(b[ok])) else 0
  expect(same_shape && same_na && max_abs <= tol * max_ref, sprintf(
    "%s: shapes equal %s, NA patterns equal %s, max abs difference %g, max relative difference %g (limit %g, relative to max |expected| %g)",
    label, same_shape, same_na, max_abs, if (max_ref > 0) max_abs / max_ref else NA_real_, tol, max_ref))
}

test_that("maize outputs agree across the four ISIMIP4 runs", {
  # The settings' input paths default to ./data/..., relative to the repo root.
  withr::local_dir(testthat::test_path("..", ".."))
  crop <- "mai"
  npk_name <- ggcmi_crop_to_inputcrop[[crop]]
  funcgroup <- isimip4_crop_to_funcgroup[[crop]]
  gf_file <- file.path(isimip4_gapfilled_path, sprintf(isimip4_gapfilled_file_pattern, npk_name))
  skip_if_not(all(file.exists(isimip4_input_files(crop, isimip4_runs))), "ISIMIP4 inputs not available")

  out_base <- withr::local_tempdir()
  local_mocked_globals(isimip4_output_base_path = out_base)
  method <- "lambda"
  var_name <- paste0("fertl_", crop)
  run_names <- c("4a-histsoc", "4b-histsoc", "4b-ssp1vlsoc-noadapt", "4b-ssp3hsoc-noadapt")
  # The returned arrays aren't kept: the outputs are read back from the files
  # written, which also checks the files, and four runs' arrays together are large.
  for (r in run_names) {
    invisible(main_isimip4(crop, r))
    gc()
  }

  round_dir <- function(r) file.path(out_base, paste0("isimip", isimip4_runs[[r]]$root))
  # The output file written for the template at index k of run r's outputs.
  out_file <- function(r, k) isimip4_output_file(round_dir(r), isimip4_runs[[r]]$outputs[[k]]$template, crop, method)
  read_out <- function(r, k) read_nc_var(out_file(r, k), var_name)
  read_flag <- function(r, k) as.integer(read_nc_var(out_file(r, k), "fill_flag"))
  # One time step of a file's fill_flag, without reading the whole array.
  read_step <- function(r, k, t) {
    nc <- ncdf4::nc_open(out_file(r, k))
    on.exit(ncdf4::nc_close(nc), add = TRUE)
    as.integer(ncdf4::ncvar_get(nc, "fill_flag", start = c(1, 1, t), count = c(-1, -1, 1),
                                collapse_degen = FALSE))
  }
  # Output file index in the run's outputs list, found by template directory and years.
  find_out <- function(r, soc, first_year) {
    which(vapply(isimip4_runs[[r]]$outputs, function(o) {
      dirname(o$template) == soc && o$years[1] == first_year
    }, logical(1)))
  }
  rep_slice <- function(slice, n) array(slice, dim = c(dim(slice), n))

  # 1. 4a and 4b histsoc agree over 1850-2021.
  a_hist <- read_timeseries_files(
    c(out_file("4a-histsoc", find_out("4a-histsoc", "histsoc", 1850)),
      out_file("4a-histsoc", find_out("4a-histsoc", "histsoc", 1901))),
    list(1850:1900, 1901:2025), var_name)
  b_hist <- read_out("4b-histsoc", find_out("4b-histsoc", "histsoc", 1850))
  a_idx <- match(1850:2021, a_hist$years)
  expect_cells_close(a_hist$data[, , a_idx, drop = FALSE], b_hist, 1e-6, "4a vs 4b histsoc 1850-2021")

  # 2. Fixed-soc files are constant over time and equal the histsoc slice for their year.
  a_year <- function(y) a_hist$data[, , match(y, a_hist$years)]
  b_year <- function(y) b_hist[, , y - 1850 + 1]
  fixed <- list(
    list("4a-histsoc", "1901soc", 1850, a_year(1901)), list("4a-histsoc", "1901soc", 1901, a_year(1901)),
    list("4a-histsoc", "2021soc", 1850, a_year(2021)), list("4a-histsoc", "2021soc", 1901, a_year(2021)),
    list("4b-histsoc", "1850soc", 1850, b_year(1850)), list("4b-histsoc", "2021soc", 2022, b_year(2021)))
  for (f in fixed) {
    k <- find_out(f[[1]], f[[2]], f[[3]])
    expect_length(k, 1)
    got <- read_out(f[[1]], k)
    expect_cells_close(got, rep_slice(f[[4]], dim(got)[3]), 1e-6, paste(f[[1]], f[[2]], f[[3]]))
  }

  # 3. Splitting 4b into histsoc and a future changes nothing. The written files
  # carry the national fill, so the whole-record scaling is filled the same way
  # before comparing: a year's mean depends only on that year's cells, so filling
  # a slice reproduces what the run that wrote those years filled.
  base <- load_gapfilled_base_rate(gf_file)
  country <- load_country_mask(isimip4_country_mask_file, base$lon, base$lat)
  anchor <- read_timeseries_files(
    file.path(isimip4_ts_roots[[isimip4_anchor$root]], isimip4_anchor$file),
    list(isimip4_anchor$years), funcgroup)
  base_ts <- timeseries_slice(anchor$data, match(isimip4_base_year, anchor$years))
  run_inputs <- function(r) {
    read_timeseries_files(
      file.path(isimip4_ts_roots[[isimip4_runs[[r]]$root]], vapply(isimip4_runs[[r]]$inputs, function(x) x$file, "")),
      lapply(isimip4_runs[[r]]$inputs, function(x) x$years), funcgroup)
  }
  hist_in <- run_inputs("4b-histsoc")
  fut_in <- run_inputs("4b-ssp1vlsoc-noadapt")
  whole <- scale_with_timeseries(base$data, abind::abind(hist_in$data, fut_in$data, along = 3),
                                 isimip4_base_year, 1850, 2100, method = method,
                                 base_timeseries = base_ts, anchor_timeseries = anchor$data)
  fill_slice <- function(slice) fill_missing_national(slice, base$data, country, base$weight)$data
  written_fut <- read_out("4b-ssp1vlsoc-noadapt", 1)
  expect_cells_close(b_hist, fill_slice(whole[, , 1:172, drop = FALSE]), 1e-5,
                     "split vs whole, histsoc")
  expect_cells_close(written_fut, fill_slice(whole[, , 173:251, drop = FALSE]), 1e-5,
                     "split vs whole, ssp1vl")
  rm(hist_in, fut_in, whole, written_fut, anchor, country); gc()

  # 4. Every diagnostics PDF exists and is non-empty. The method directory and
  # name tag exist only when several scaling methods are configured (see
  # isimip4_output_file), and main_isimip4() applies the same rule here.
  multi_method <- length(isimip4_scaling_methods) > 1
  for (r in run_names) {
    ts_years <- unlist(lapply(isimip4_runs[[r]]$inputs, function(x) x$years))
    method_diag_dir <- if (multi_method) file.path(round_dir(r), "diagnostics", method) else
      file.path(round_dir(r), "diagnostics")
    pdf <- file.path(method_diag_dir, sprintf(
      "n-fertilizer_%s_%s_%s%d_%d_diagnostics.pdf", crop, r,
      if (multi_method) paste0(method, "_") else "", min(ts_years), max(ts_years)))
    expect_true(file.exists(pdf) && file.size(pdf) > 0, label = pdf)
  }

  # 5. No large jumps at the 2021/2022 boundary.
  for (r in c("4b-ssp1vlsoc-noadapt", "4b-ssp3hsoc-noadapt")) {
    fut_2022 <- read_out(r, 1)[, , 1]
    hist_2021 <- b_hist[, , 172]
    # Filled cells hold the mean of the run they sit in, so a step across the
    # split there is a property of the fill and not of the anchor the 50 kg
    # limit protects: compare the cells that keep their own series' rate.
    keep <- read_step("4b-histsoc", 1, 172) == 0L & read_step(r, 1, 1) == 0L
    expect_no_large_boundary_jumps(hist_2021, fut_2022, base$lon, base$lat, r, keep = keep)
    step <- abs(fut_2022 - hist_2021)
    cat(sprintf("%s: 2021 -> 2022 step on filled cells, max %.1f kg N/ha (%d cells filled in 2022)\n",
                r, suppressWarnings(max(step[!keep], na.rm = TRUE)), sum(!keep)))
  }

  # 6. The delivered files hold a rate on every land cell-year and say where it
  # came from: ISIMIP's crop series leave NA on much of the land the base map
  # covers, and fill_missing_national() replaces it with that year's national
  # (or, where a country has no scaled cell, global) mean.
  for (r in run_names) {
    k <- which(vapply(isimip4_runs[[r]]$outputs, function(o) is.na(o$fixed_year),
                      logical(1)))[1]
    v <- read_out(r, k)
    flag <- read_flag(r, k)
    land <- array(!is.na(base$data), dim = dim(v))
    expect_equal(sum(is.na(v) & land), 0, label = paste(r, ": NA left on land"))
    expect_true(all(sort(unique(as.vector(flag))) %in% fill_flag_values()),
                label = paste(r, ": fill_flag codes"))
    expect_true(any(flag == 1L), label = paste(r, ": national mean used somewhere"))
    rm(v, flag, land); gc()
  }

  # 7. Where the ssp1vl series stops - LUH3 leaves maize in that projection -
  # the delivered field continues from the national mean instead of going NA.
  series <- read_timeseries_files(
    file.path(isimip4_ts_roots[["4b"]],
              isimip4_runs[["4b-ssp1vlsoc-noadapt"]]$inputs[[1]]$file),
    list(2022:2100), funcgroup)
  last_year <- dim(series$data)[3]
  stopped <- is.na(series$data[, , last_year]) & !is.na(base$data)
  out_last <- read_out("4b-ssp1vlsoc-noadapt", 1)[, , last_year]
  expect_gt(sum(stopped), 0)
  expect_equal(sum(is.na(out_last[stopped])), 0)
  rm(series, out_last, stopped); gc()
})
