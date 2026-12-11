# ============================================================================
# Shared functions for the NPKGRIDS -> GGCMI phase-4 N-fertilizer pipeline
# ============================================================================
# Sourced at the end of npkgrids_pipeline_settings.R, so every stage that reads
# the settings also gets these; no stage defines any of them itself. Definitions
# only - sourcing runs nothing - and the few that need a setting read it when
# CALLED (npk_country_mask: AGG_FACTOR, COUNTRY_MASK_FILE, CROPGRIDS_DIR;
# npk_run_stamp: NUTRIENT, REFYEAR, WEIGHT_VAR, AGG_FACTOR), so a stage can never
# pick up a stale helper and a stage may narrow CROPS for its own loop without
# changing what a hand-off records.
#
# Contents: block grid helpers, axis alignment, the country mask (one build and
# one cache for the whole pipeline), input-file discovery pinned to one dataset
# version, area-weighted statistics, and the run stamp that lets a stage hand-off
# say which settings produced it.
# ============================================================================

# ----------------------------------------------------------------------------
# Block grid helpers (lon is the fast axis, matching ncdf4 output)
# ----------------------------------------------------------------------------

# Sum each AGG_FACTOR x AGG_FACTOR block of a lon x lat array.
block_sum <- function(x, factor) {
  nlon <- nrow(x) / factor
  nlat <- ncol(x) / factor
  if (nlon %% 1 != 0 || nlat %% 1 != 0)
    stop(sprintf("array %dx%d is not divisible by factor %d",
                 nrow(x), ncol(x), factor))
  rowSums(aperm(array(x, dim = c(factor, nlon, factor, nlat)),
                c(2, 4, 1, 3)), dims = 2)
}

# Mean over each block, ignoring non-finite input cells (NA where a block has
# no finite cell).
block_mean <- function(x, factor) {
  s <- block_sum(ifelse(is.finite(x), x, 0), factor)
  n <- block_sum(ifelse(is.finite(x), 1, 0), factor)   # keep matrix dims
  out <- s / n
  out[n <= 0] <- NA
  out
}

# Mean of an input coordinate vector over each consecutive block of `factor`.
block_coord <- function(coord, factor) {
  if (length(coord) %% factor != 0)
    stop(sprintf("axis of %d values is not divisible by factor %d",
                 length(coord), factor))
  colMeans(matrix(coord, nrow = factor))
}

# Ensure a data array is laid out (lon, lat). lon and lat have distinct lengths,
# so the orientation is unambiguous; this is the one grid issue that comparing
# the 1-D coordinate vectors cannot reveal.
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

# Nearest-index map from a target axis onto a source axis, by value. Robust to
# the lon conventions (0..360 vs -180..180, via wrap) and to either direction.
# Stops when a target coordinate is further than `tol` degrees from its match:
# a mis-aligned grid must fail loudly, not silently mis-attribute cells.
nearest_axis <- function(target, source, wrap = FALSE, tol = 0.4) {
  n <- length(source)
  ord <- order(source)
  s <- source[ord]
  if (wrap) {
    t2 <- target %% 360
    s3 <- c(s - 360, s, s + 360)
    p <- pmin(pmax(findInterval(t2, s3), 1L), length(s3) - 1L)
    a <- s3[p]; b <- s3[p + 1L]
    useB <- abs(b - t2) <= abs(a - t2)
    dist <- ifelse(useB, abs(b - t2), abs(a - t2))
    idx <- ord[((ifelse(useB, p + 1L, p) - 1L) %% n) + 1L]
  } else {
    p <- pmin(pmax(findInterval(target, s), 1L), n - 1L)
    a <- s[p]; b <- s[p + 1L]
    useB <- abs(b - target) <= abs(a - target)
    dist <- ifelse(useB, abs(b - target), abs(a - target))
    idx <- ord[ifelse(useB, p + 1L, p)]
  }
  if (length(dist) && max(dist, na.rm = TRUE) > tol)
    stop(sprintf("coordinate alignment failed: max offset %.4g deg > tol %.4g",
                 max(dist, na.rm = TRUE), tol))
  idx
}

# Modal positive country code per 0.5 deg cell (factor x factor native cells);
# NA where no land. Ties go to the lower code, so the result is reproducible.
modal_country <- function(code, factor) {
  land <- is.finite(code) & code > 0
  codes <- sort(unique(as.vector(code[land])))
  nlon <- nrow(code) / factor
  nlat <- ncol(code) / factor
  best <- matrix(NA_real_, nrow = nlon, ncol = nlat)
  bestcnt <- matrix(0, nrow = nlon, ncol = nlat)
  for (k in codes) {
    cnt <- block_sum((code == k) & land, factor)
    upd <- cnt > bestcnt
    best[upd] <- k
    bestcnt[upd] <- cnt[upd]
  }
  best
}

# ----------------------------------------------------------------------------
# Area-weighted statistics (NA-safe: non-finite values drop out of BOTH the
# numerator and the weights, so a partially missing field yields a number for
# what is there, or NA when nothing is, instead of a diluted mean)
# ----------------------------------------------------------------------------
wmean <- function(x, w) {
  k <- is.finite(x) & is.finite(w) & w > 0
  if (!any(k)) return(NA_real_)
  sum(x[k] * w[k]) / sum(w[k])
}

# Weighted empirical quantiles; NA for every requested probability when the
# inputs hold no usable value.
wquant <- function(x, w, probs) {
  k <- is.finite(x) & is.finite(w) & w > 0
  if (!any(k)) return(rep(NA_real_, length(probs)))
  xs <- x[k]; ws <- w[k]
  o <- order(xs)
  xs <- xs[o]; ws <- ws[o]
  cw <- (cumsum(ws) - 0.5 * ws) / sum(ws)
  approx(cw, xs, xout = probs, rule = 2)$y
}

# ----------------------------------------------------------------------------
# Input files: one dataset version per directory
#
# The raw downloads are versioned archives (NPKGRIDSv1.08_<crop>.nc) and the
# download scripts write a data.json next to them. A directory that holds two
# dataset versions would otherwise let different crops - or the rates and the
# areas of one crop - come from different vintages without a word, so the
# version is pinned here: the one data.json names, or else the only one there.
# ----------------------------------------------------------------------------

# "NPKGRIDSv1.08_wheat.nc" -> "1.08"; NA when the name carries no version.
npk_file_version <- function(path) {
  vapply(basename(path), function(bn) {
    m <- regmatches(bn, regexec("^[A-Za-z]+v([0-9][0-9.]*)_", bn))[[1]]
    if (length(m) < 2) NA_character_ else m[2]
  }, character(1), USE.NAMES = FALSE)
}

# "NPKGRIDSv1.08_wheat.nc" -> "wheat"; NA when the name does not follow the
# <STEM>v<version>_<crop>.nc convention.
npk_file_crop <- function(path) {
  vapply(basename(path), function(bn) {
    m <- regmatches(bn, regexec("^[A-Za-z]+v[0-9.]+_(.*)[.]nc$", bn))[[1]]
    if (length(m) < 2) NA_character_ else m[2]
  }, character(1), USE.NAMES = FALSE)
}

# The dataset version the directory's data.json describes, taken from the file
# the script measured (inspection.representative_file), not from a hand-written
# field. NULL when data.json is absent or names no versioned file.
npk_pinned_version <- function(dir) {
  f <- file.path(dir, "data.json")
  if (!file.exists(f)) return(NULL)
  v <- NA_character_
  if (suppressWarnings(requireNamespace("jsonlite", quietly = TRUE)))
    v <- tryCatch({
      j <- suppressWarnings(jsonlite::fromJSON(f, simplifyVector = TRUE))
      npk_file_version(j$inspection$representative_file[1])
    }, error = function(e) NA_character_)
  if (length(v) != 1 || is.na(v)) {         # text read, for a bare R install
    txt <- try(readLines(f, warn = FALSE), silent = TRUE)
    if (!inherits(txt, "try-error")) {
      ln <- grep("representative_file", txt, value = TRUE)[1]
      if (!is.na(ln)) {
        m <- regmatches(ln, regexec("\"([A-Za-z]+v[0-9.]+_[^\"/\\\\]+[.]nc)\"",
                                    ln))[[1]]
        if (length(m) > 1) v <- npk_file_version(m[2])
      }
    }
  }
  if (length(v) != 1 || is.na(v)) NULL else v
}

# Per-crop input files as a named character vector (name = crop), all from one
# dataset version, or an error saying why there is no single version to use.
# `stem` is the dataset name without the version, e.g. "NPKGRIDS".
npk_crop_files <- function(dir, stem, label = basename(dir)) {
  if (!dir.exists(dir)) stop(label, ": no such directory: ", dir)
  f <- list.files(dir, pattern = paste0(stem, "v[0-9.]+_.*[.]nc$"),
                  full.names = TRUE, recursive = TRUE)
  if (!length(f))
    stop(label, ": no ", stem, "v<version>_<crop>.nc files under ", dir,
         " - run the matching download_ script")
  ver <- npk_file_version(f)
  pin <- npk_pinned_version(dir)
  if (!is.null(pin)) {
    hit <- !is.na(ver) & ver == pin
    if (!any(hit))
      stop(label, ": data.json pins dataset version ", pin,
           " but no such file is under ", dir, " - rerun the download script")
    f <- f[hit]
  } else {
    seen <- sort(unique(ver[!is.na(ver)]))
    if (length(seen) > 1)
      stop(label, ": files of several dataset versions under ", dir, " (",
           paste(seen, collapse = ", "),
           ") - keep one version, or write data.json with the download script")
  }
  crop <- npk_file_crop(f)
  if (anyNA(crop))
    stop(label, ": file name(s) not in the ", stem, "v<version>_<crop>.nc form: ",
         paste(basename(f)[is.na(crop)], collapse = ", "))
  dup <- crop[duplicated(crop)]
  if (length(dup))
    stop(label, ": several files for crop(s) ",
         paste(sort(unique(dup)), collapse = ", "), " under ", dir)
  structure(setNames(f, crop), version = npk_file_version(f)[1])
}

# The file of one crop out of a npk_crop_files() vector, or NULL when that vector
# does not have the crop. The helper exists because [[ on a NAMED CHARACTER
# vector errors ("subscript out of bounds") on an absent name instead of
# returning NULL, so a caller cannot test the result of [[ directly; the name has
# to be looked up first. A caller that must have the file stops with its own
# message, a caller that can skip the crop warns and continues.
npk_file_for <- function(files, crop)
  if (crop %in% names(files)) files[[crop]] else NULL

# A single, unversioned input file (the country mask), or an error - never a
# silent first match.
npk_find_file <- function(dir, pattern, label) {
  if (!dir.exists(dir)) stop(label, ": no such directory: ", dir)
  f <- list.files(dir, pattern = pattern, full.names = TRUE, recursive = TRUE)
  if (!length(f))
    stop(label, ": nothing matching ", pattern, " under ", dir)
  if (length(f) > 1)
    stop(label, ": several matching files under ", dir, ": ",
         paste(basename(f), collapse = ", "), " - keep one")
  f[[1]]
}

# Open a netCDF this pipeline wrote, or a message saying which file is missing
# (the stages read each other's outputs, so "no such file" is always a stage
# that has not run yet).
npk_open <- function(file, label) {
  if (!file.exists(file))
    stop(label, ": not found: ", file,
         " - run the stage that writes it first")
  ncdf4::nc_open(file)
}

# Read a variable by name, naming the file and the variables it does have: the
# area variable's name follows WEIGHT_VAR and the rate's follows NUTRIENT, so a
# mismatch is a settings change, not a mystery.
npk_get_var <- function(nc, var, file = nc$name) {
  if (!var %in% names(nc$var))
    stop("variable '", var, "' not in ", basename(file), " (it has: ",
         paste(names(nc$var), collapse = ", "), ")")
  ncdf4::ncvar_get(nc, var)
}

# ----------------------------------------------------------------------------
# Country mask: the 0.5 deg modal-country grid, cached once for the pipeline
#
# One build, one cache, one validation. The cache is reused only when it was
# built from the same mask file on the same grid, so neither a dataset change
# nor a repointed output directory can leave a stale mask in use.
# ----------------------------------------------------------------------------
npk_country_mask <- function(lon05, lat05, factor = AGG_FACTOR,
                             cache = COUNTRY_MASK_FILE, write_cache = TRUE,
                             required = TRUE) {
  mask_file <- tryCatch(
    npk_find_file(CROPGRIDS_DIR, "Countries_[0-9]+[.]nc$",
                  "CROPGRIDS country mask"),
    error = function(e) NULL)
  if (!is.null(cache) && file.exists(cache)) {
    m <- tryCatch(readRDS(cache), error = function(e) NULL)
    ok <- !is.null(m) &&
      isTRUE(all.equal(as.numeric(attr(m, "lon")), as.numeric(lon05))) &&
      isTRUE(all.equal(as.numeric(attr(m, "lat")), as.numeric(lat05))) &&
      (is.null(mask_file) || identical(attr(m, "mask_file"),
                                       basename(mask_file)))
    # an unusable cache and no mask file to rebuild from is only fatal if the
    # caller needs the mask; the raw directory may legitimately be absent
    # (skipdirs) while a valid cache of the same grid is on disk
    if (ok) return(m)
  }
  if (is.null(mask_file)) {
    if (required) stop("no Countries_<year>.nc under ", CROPGRIDS_DIR)
    return(NULL)
  }
  nc <- ncdf4::nc_open(mask_file)
  cvar <- setdiff(names(nc$var), c("lon", "lat", "longitude", "latitude"))[1]
  if (is.na(cvar)) {
    ncdf4::nc_close(nc)
    if (required) stop("no country variable in ", mask_file)
    return(NULL)
  }
  clon <- ncdf4::ncvar_get(nc, "lon"); clat <- ncdf4::ncvar_get(nc, "lat")
  code <- ncdf4::ncvar_get(nc, cvar)
  ncdf4::nc_close(nc)
  message("country mask: modal ", cvar, " from ", basename(mask_file),
          " at factor ", factor)
  cc <- modal_country(orient_lonlat(code, clon, clat, cvar), factor)
  # the modal resample keeps the mask file's own conventions, so re-align to the
  # product grid by matching cell centres (handles lon roll / lat direction)
  li <- nearest_axis(lon05, block_coord(clon, factor), wrap = TRUE)
  ai <- nearest_axis(lat05, block_coord(clat, factor), wrap = FALSE)
  m <- cc[li, ai, drop = FALSE]
  attr(m, "lon") <- lon05
  attr(m, "lat") <- lat05
  attr(m, "mask_file") <- basename(mask_file)
  if (!is.null(cache) && isTRUE(write_cache)) {
    dir.create(dirname(cache), recursive = TRUE, showWarnings = FALSE)
    if (!tryCatch({ saveRDS(m, cache); TRUE }, error = function(e) FALSE,
                  warning = function(w) FALSE))
      message("country mask: could not write ", cache,
              " (rebuilt on the next run)")
  }
  m
}

# ----------------------------------------------------------------------------
# Stage hand-offs: always written, stamped with the settings that wrote them
#
# Every stage rewrites its whole hand-off, so a report never reads figures a
# previous run left behind; the stamp lets the reader warn when what is on disk
# was produced under different settings or before the products it describes.
# ----------------------------------------------------------------------------
# The settings that decide what a stage's numbers mean. Writers add their own
# fields (which crops actually ran, which files were read) through `extra`.
npk_run_stamp <- function(extra = list()) {
  c(list(ran_on = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
         nutrient = NUTRIENT, refyear = REFYEAR, weight_var = WEIGHT_VAR,
         agg_factor = AGG_FACTOR),
    extra)
}

npk_write_rds <- function(obj, file, extra = list()) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  attr(obj, "stamp") <- npk_run_stamp(extra)
  saveRDS(obj, file)
  invisible(file)
}

# Read a hand-off: NULL when absent, warning when unreadable, warning when its
# stamp names settings that differ from the current ones.
npk_read_rds <- function(file, label, quiet = FALSE) {
  if (!file.exists(file)) return(NULL)
  obj <- tryCatch(readRDS(file), error = function(e) NULL)
  if (is.null(obj)) {
    warning(label, ": cannot read ", file, " - rerun the stage that writes it")
    return(NULL)
  }
  st <- attr(obj, "stamp")
  if (is.null(st)) {
    if (!isTRUE(quiet))
      warning(label, " carries no run stamp (written by an earlier version of ",
              "the stage) - rerun it to be sure it matches the current settings")
    return(obj)
  }
  now <- npk_run_stamp()
  diff <- character(0)
  for (k in c("nutrient", "refyear", "weight_var", "agg_factor")) {
    was <- st[[k]]
    if (is.null(was) || !identical(as.character(was), as.character(now[[k]])))
      diff <- c(diff, sprintf("%s %s (now %s)", k,
                              if (is.null(was)) "unset" else as.character(was),
                              as.character(now[[k]])))
  }
  if (length(diff) && !isTRUE(quiet))
    warning(label, " was written with different settings (",
            paste(diff, collapse = ", "),
            ") - rerun the stage that writes it")
  obj
}

# Warn when a hand-off is older than the files it is supposed to describe.
npk_warn_if_outdated <- function(rds_file, newer_than, label) {
  if (!file.exists(rds_file) || !length(newer_than)) return(invisible(FALSE))
  if (any(file.mtime(newer_than) > file.mtime(rds_file), na.rm = TRUE)) {
    warning(label, " is older than the files it reports on - rerun the stage ",
            "that writes it")
    return(invisible(TRUE))
  }
  invisible(FALSE)
}
