################################################################################
## Copyright (C) 2024 Potsdam Institute for Climate Impact Research (PIK),    ##
## see COPYRIGHT file.                                                        ##
##                                                                            ##
## This file is licensed under GNU AGPL Version 3 or later. See LICENSE file   ##
## or go to http://www.gnu.org/licenses/                                      ##
################################################################################

################################################################################
## Download the CROPGRIDS dataset (Tang et al., Scientific Data, 2023) from   ##
## figshare: CROPGRIDS, doi: 10.6084/m9.figshare.22491997.v7                  ##
##                                                                            ##
## 173 crops, 0.05 deg, harvested and crop (physical) area circa 2020.        ##
## Used here as growing-area weights when aggregating NPKGRIDS to 0.5 deg.    ##
################################################################################

# Clean up memory
rm(list = ls(all.names = TRUE))

if (!"jsonlite" %in% rownames(installed.packages())) {
  stop("Please install missing package 'jsonlite'")
}

################################################################################
## Settings                                                                    ##
################################################################################
FIGSHARE_API_URL <- "https://api.figshare.com/v2"
ARTICLE_ID <- 22491997
VERSION    <- 7
# npkgrids_pipeline_settings.R is pure definitions + Sys.getenv(), so it
# is always read fresh: a long-lived R session can never work from stale
# settings variables.
.np_cfg <- "npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg)) .np_cfg <- "../npkgrids_pipeline_settings.R"
if (!file.exists(.np_cfg))
  stop("npkgrids_pipeline_settings.R not found - run from the repository root")
source(.np_cfg)
DEST_DIR <- CROPGRIDS_DIR
DOWNLOAD_PNG <- FALSE
UNZIP <- TRUE
# data.json is fully generated - nothing in it needs hand-editing - so an
# existing one is rewritten; FALSE keeps the file as it is.
FORCE_JSON <- TRUE
# Provenance metadata written to DEST_DIR/data.json: the figshare record
# (DOI, citation, license, per-file md5), this download's checksum outcome and a
# header-level check of what actually arrived.
DATASET <- "CROPGRIDS"
SOURCE_URL <- "https://figshare.com/articles/dataset/CROPGRIDS/22491997/7"
SCRIPT_NAME <- "download_tang_2024_CROPGRIDS.R"
CONTENT <- list(
  vars = c("harvarea", "croparea", "qual", "set"),
  units = "ha (harvarea / croparea); dimensionless (qual, set)",
  grid = "0.05 deg WGS84, lon 7200 x lat 3600",
  ocean_flag = "-1 (also treated as missing)",
  crops = 173L,
  # no numbering scheme is claimed here: the cell values are CROPGRIDS' own
  # country numbers and the mask file carries the mapping itself, so the file is
  # the reference (the numbers are NOT UNSD m49 codes - grid 27 is Brazil, whose
  # m49 code is 76, and m49 27 is Bermuda)
  country_mask = paste0("Countries_2018.nc - land + country mask; its 'List of ",
                        "countries' attribute maps each grid value to the ",
                        "country name and its ISO2/ISO3 and m49 codes")
)

if (!dir.exists(DEST_DIR)) {
  dir.create(DEST_DIR, recursive = TRUE)
}
timeout <- options(
  timeout = max(600, getOption("timeout")),
  warn = max(1, getOption("warn"))
)

################################################################################
## Query figshare metadata and select files to download                        ##
################################################################################
api_url <- paste0(FIGSHARE_API_URL, "/articles/", ARTICLE_ID,
                  "/versions/", VERSION)
cat("Querying figshare:", api_url, "\n")
meta <- jsonlite::fromJSON(api_url)
files <- meta$files

keep <- rep(TRUE, nrow(files))
if (!DOWNLOAD_PNG) {
  keep <- !grepl("PNG", files$name, ignore.case = TRUE)
}
files <- files[keep, c("name", "download_url", "computed_md5", "size")]

cat("Downloading", nrow(files), "file(s) to", sQuote(DEST_DIR), "\n")

################################################################################
## Download each file and verify checksum                                     ##
################################################################################
# The per-file outcome is recorded and written to data.json, so the provenance
# file states whether the download actually arrived intact.
v_state <- rep("not checked", nrow(files))
for (i in seq_len(nrow(files))) {
  f_name <- files$name[i]
  f_url  <- files$download_url[i]
  f_md5  <- files$computed_md5[i]
  dest   <- file.path(DEST_DIR, f_name)

  if (file.exists(dest) && nzchar(f_md5) &&
      identical(unname(tools::md5sum(dest)), f_md5)) {
    cat("Skip (present, checksum OK):", f_name, "\n")
    v_state[i] <- "present, md5 verified"
    next
  }

  cat(sprintf("[%d/%d] %s (%.1f MB)\n", i, nrow(files), f_name,
              files$size[i] / 1e6))
  status <- 1
  tryCatch(
    status <- download.file(url = f_url, destfile = dest, quiet = TRUE,
                            mode = "wb"),
    error = function(e) message(e$message)
  )
  if (status != 0) {
    message("Non-success exit code by download.file() for file ", f_name)
    v_state[i] <- "download failed"
    next
  }
  if (nzchar(f_md5)) {
    md5_actual <- unname(tools::md5sum(dest))
    if (!identical(md5_actual, f_md5)) {
      warning("MD5 mismatch for ", f_name, " (expected ", f_md5,
              ", got ", md5_actual, ")")
      v_state[i] <- "downloaded, MD5 MISMATCH"
    } else {
      v_state[i] <- "downloaded, md5 verified"
    }
  } else {
    v_state[i] <- "downloaded, no checksum published by figshare"
  }
  Sys.sleep(1)
}

################################################################################
## Extract downloaded zip archives                                             ##
################################################################################
if (UNZIP) {
  zips <- list.files(DEST_DIR, pattern = "[.]zip$", full.names = TRUE,
                     ignore.case = TRUE)
  for (z in zips) {
    exdir <- file.path(DEST_DIR,
                       sub("[.]zip$", "", basename(z), ignore.case = TRUE))
    if (!dir.exists(exdir)) dir.create(exdir, recursive = TRUE)
    cat("Extracting", basename(z), "->", basename(exdir), "\n")
    unzip(zipfile = z, exdir = exdir)
  }
}

################################################################################
## Check what arrived: checksums, file counts, NetCDF headers                  ##
################################################################################
# Everything in this block is measured by the script itself, so data.json
# describes the download: did every published file arrive, does its checksum
# match, do the extracted files contain the promised variables on the promised
# grid. Only file headers are opened - no pixel data is read. What the pipeline
# then does with the data is documented in README.md and in the metadata the
# product files carry themselves.
nc_files <- list.files(DEST_DIR, pattern = "[.]nc$", full.names = TRUE,
                       recursive = TRUE, ignore.case = TRUE)
inspection <- list(checked = FALSE,
                   note = "ncdf4 not installed - NetCDF files not opened")
if (length(nc_files) == 0) {
  inspection$note <- "no NetCDF files below DEST_DIR (archives not extracted?)"
} else if (requireNamespace("ncdf4", quietly = TRUE)) {
  cat("Inspecting the extracted NetCDF headers:", length(nc_files), "files\n")
  nc_vars <- lapply(nc_files, function(f) {
    nc <- tryCatch(ncdf4::nc_open(f), error = function(e) NULL)
    if (is.null(nc)) return(NULL)
    on.exit(ncdf4::nc_close(nc))
    names(nc$var)
  })
  opened <- !vapply(nc_vars, is.null, logical(1))
  # a file carrying the primary variable represents a crop layer; the country
  # mask and other reference files have their own variables and their own grid,
  # so the geometry is taken from one crop file
  is_main <- vapply(nc_vars, function(v) !is.null(v) && CONTENT$vars[1] %in% v,
                    logical(1))
  geo <- NULL
  if (any(is_main)) {
    fmain <- nc_files[which(is_main)[1]]
    nc <- ncdf4::nc_open(fmain)
    dn <- vapply(nc$dim, function(d) d$name, character(1))
    ax <- function(nm) {
      i <- which(dn == nm)
      if (length(i)) nc$dim[[i[1]]]$vals else NULL
    }
    lo <- ax("lon"); la <- ax("lat")
    geo <- list(
      representative_file = basename(fmain),
      dims = setNames(lapply(nc$dim, function(d) d$len), dn),
      resolution_deg = if (length(lo) > 1)
        round((max(lo) - min(lo)) / (length(lo) - 1), 5) else NA_real_,
      lon_range = if (length(lo)) range(lo) else NULL,
      lat_range = if (length(la)) range(la) else NULL,
      global_attributes = lapply(nc$attrs, function(a)
        paste(unlist(a), collapse = "; ")))
    ncdf4::nc_close(nc)
  }
  inspection <- c(
    list(checked = TRUE,
         nc_files = length(nc_files),
         files_opened = sum(opened),
         files_unreadable = basename(nc_files)[!opened],
         files_per_expected_variable = lapply(CONTENT$vars, function(v)
           sum(vapply(nc_vars, function(x) !is.null(x) && v %in% x, logical(1)))),
         crop_files = sum(is_main),
         variables_found = sort(unique(unlist(nc_vars)))),
    geo)
  cat(sprintf("  opened %d/%d; %d file(s) carry %s; geometry from %s\n",
              sum(opened), length(nc_files), sum(is_main), CONTENT$vars[1],
              if (is.null(geo)) "none" else geo$representative_file))
}

################################################################################
## Write provenance data.json (regenerated; FORCE_JSON at the top)              ##
################################################################################
json_path <- file.path(DEST_DIR, "data.json")
role <- ifelse(grepl("[.]zip$", files$name, ignore.case = TRUE), "archive",
         ifelse(grepl("[.]pdf$", files$name, ignore.case = TRUE),
                "documentation", "reference"))
file_records <- lapply(seq_len(nrow(files)), function(i) {
  rec <- list(name = files$name[i], size = files$size[i],
              md5 = files$computed_md5[i], url = files$download_url[i],
              role = role[i], checksum = v_state[i])
  if (identical(role[i], "archive")) {
    rec$extracted_to <- paste0(sub("[.]zip$", "", files$name[i],
                                   ignore.case = TRUE), "/")
  }
  rec
})
verification <- list(
  checksum_source = "figshare article metadata (computed_md5)",
  files_expected = nrow(files),
  files_on_disk = sum(file.exists(file.path(DEST_DIR, files$name))),
  md5_verified = sum(grepl("verified", v_state)),
  md5_mismatch = files$name[grepl("MISMATCH", v_state)],
  download_failed = files$name[v_state == "download failed"]
)
origin <- list(
  schema = "raw_data/data.json/v1",
  dataset = DATASET,
  doi = meta$doi,
  figshare_id = ARTICLE_ID,
  figshare_version = VERSION,
  citation = meta$citation,
  authors = meta$authors$full_name,
  license = meta$license$name,
  source_url = SOURCE_URL,
  published_date = meta$published_date,
  downloaded_on = format(Sys.Date()),
  downloaded_by = SCRIPT_NAME,
  files = file_records,
  content = CONTENT,
  verification = verification,
  inspection = inspection
)
if (file.exists(json_path) && !isTRUE(FORCE_JSON)) {
  cat("data.json exists and FORCE_JSON is FALSE - keeping:", json_path, "\n")
} else {
  # every field above is generated, so a rewrite loses nothing - unless someone
  # added a section by hand, which is reported instead of being dropped silently
  if (file.exists(json_path)) {
    old <- tryCatch(names(jsonlite::fromJSON(json_path, simplifyVector = FALSE)),
                    error = function(e) character(0))
    extra <- setdiff(old, names(origin))
    if (length(extra))
      warning("rewriting ", json_path, " drops field(s) this script does not ",
              "generate: ", paste(extra, collapse = ", "))
  }
  writeLines(
    jsonlite::toJSON(origin, auto_unbox = TRUE, pretty = TRUE,
                      na = "null", null = "null"),
    json_path
  )
  cat("Wrote", json_path, "\n")
}

# Reset timeout and warning level
options(timeout)
