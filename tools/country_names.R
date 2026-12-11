# ============================================================================
# Country code -> country name for the CROPGRIDS country grid
# ============================================================================
# The mask file (CROPGRIDS Countries_2018.nc) carries the mapping itself in its
# global 'List of countries' attribute, one entry per country:
#   " 107 - KZ, KAZ; 398: Kazakhstan > Kazakhstan Republic "
#          ^grid value      ^m49 code     ^short name   ^full name
# The GRID values are CROPGRIDS' own numbers, not the m49 codes in the same
# entry: grid 27 is Brazil, whose m49 code is 76, while m49 27 is Bermuda. A
# product cell must therefore be joined by this list, never as an m49 code.
# ncdf4 hands that one attribute back as NULL (a ~13 kB string in an HDF5 heap),
# so the list is recovered from the file's own bytes when needed and cached as a
# CSV in GAP_DIR. Only report labels depend on it, so every route here is
# optional and none of them may interrupt a run: the result is an empty map when
# nothing could be read, and the callers then print "country <code>".
#
# Source it after npkgrids_pipeline_settings.R (paths are taken from there):
#   source("tools/country_names.R")
#   map <- country_code_map()      # character vector, names = grid codes
# ============================================================================

# one entry of the list: grid code, ISO2 + ISO3, m49 code, short name
.CN_ENTRY <- "[0-9]{1,4} - [^;\\n]{1,12};[ ]{0,80}[0-9]{1,4}: [^>\\n]{1,60}>"

.cn_empty <- function() stats::setNames(character(0), character(0))

.cn_setting <- function(name) {
  if (exists(name, inherits = TRUE)) get(name, inherits = TRUE) else NA_character_
}

# The attribute is stored as UTF-8 that was encoded twice, so "Cote d'Ivoire"
# with its circumflex arrives as the bytes C3 83 C2 B4 and reads back as
# "CÃ´te". One latin1 round trip undoes that; names that are not double-encoded
# (everything else here is plain ASCII) come back unchanged.
.cn_utf8_undouble <- function(x) {
  hit <- grepl("[\u00c2\u00c3]", x)
  if (!any(hit)) return(x)
  repair <- function(s) {
    bytes <- tryCatch(iconv(s, from = "UTF-8", to = "LATIN1"),
                      error = function(e) NA_character_,
                      warning = function(w) NA_character_)
    out <- if (is.na(bytes)) NA_character_ else
      tryCatch(iconv(bytes, from = "UTF-8", to = "UTF-8"),
               error = function(e) NA_character_,
               warning = function(w) NA_character_)
    if (is.na(out)) s else out
  }
  x[hit] <- vapply(x[hit], repair, character(1), USE.NAMES = FALSE)
  x
}

# code and short name out of the text of one entry (" 107 - KZ, KAZ; 398:
# Kazakhstan > Kazakhstan Republic "); NULL when it holds no name. The list is
# padded to a fixed width per entry, so runs of spaces go first and the entry
# fits one line.
.cn_entry_pair <- function(txt) {
  txt <- trimws(gsub("[ ]{2,}", " ", txt))
  code <- sub(" .*$", "", txt)
  nm <- trimws(sub(" *>.*$", "", sub("^[^:]*: *", "", txt)))
  if (!nzchar(code) || !nzchar(nm)) return(NULL)
  c(code = code, name = .cn_utf8_undouble(nm))
}

# entry pairs -> named character vector of short names by grid value; the first
# entry wins for a code that appears twice
.cn_map <- function(pairs) {
  pairs <- pairs[!vapply(pairs, is.null, logical(1))]
  if (!length(pairs)) return(.cn_empty())
  code <- vapply(pairs, function(p) p[["code"]], character(1))
  nm <- vapply(pairs, function(p) p[["name"]], character(1))
  first <- !duplicated(code)
  stats::setNames(nm[first], code[first])
}

# Parses the body of a country list (" 107 - KZ, KAZ; 398: Kazakhstan > ...")
# into a named character vector of short names keyed by the grid value.
.cn_parse_list <- function(txt) {
  txt <- paste0(txt, collapse = " ")
  if (!nzchar(txt)) return(.cn_empty())
  txt <- gsub("[ ]{2,}", " ", txt)
  # gsub + a literal marker, not strsplit on a zero-width lookahead: the latter
  # would also cut inside the grid codes ("10" -> "1" + "0 - ...").
  marked <- gsub(paste0("(", .CN_ENTRY, ")"), "\n\\1\n", txt, perl = TRUE)
  parts <- strsplit(marked, "\n", fixed = TRUE)[[1]]
  parts <- parts[grepl(paste0("^(", .CN_ENTRY, ")$"), parts, perl = TRUE)]
  .cn_map(lapply(parts, .cn_entry_pair))
}

# Reads the country list from the file's bytes. The search runs on an ASCII twin
# of the file: every byte that is not printable ASCII becomes a space, byte for
# byte, so the twin is the same length and a position in it is the same position
# in the file. Matching on the twin keeps the structural bytes HDF5 puts around
# the attribute out of the regex and out of any text decoding; the bytes behind
# one match are decoded on their own, as the UTF-8 text they are. Whole-file
# text conversion would instead put the netCDF's non-UTF-8 bytes in front of
# iconv and the regexes as one string, which either fails outright or corrupts
# the names, and no name survives either. Deliberately a raw read of a netCDF
# file, for label text ncdf4 will not return; a future file whose attribute is
# stored differently simply yields no names, and one unreadable entry costs only
# its own label.
.cn_from_bytes <- function(path) {
  scan <- function() {
    size <- file.info(path)$size
    if (is.na(size) || size < 1e3 || size > 5e8) return(.cn_empty())
    b <- readBin(path, what = "raw", n = size)
    if (!length(b)) return(.cn_empty())
    a <- as.integer(b)
    a[a < 32L | a > 126L] <- 32L
    twin <- rawToChar(as.raw(a))
    at <- gregexpr(paste0("(", .CN_ENTRY, ")"), twin, perl = TRUE)[[1]]
    if (!length(at) || at[1] < 0) return(.cn_empty())
    len <- attr(at, "match.length")
    # one entry at a time: an entry that is not valid UTF-8 drops out instead of
    # taking the list with it
    one <- function(i) tryCatch({
      txt <- rawToChar(b[seq.int(at[i], length.out = len[i])])
      Encoding(txt) <- "UTF-8"          # ASCII entries are unaffected by this
      .cn_entry_pair(txt)
    }, error = function(e) NULL, warning = function(w) NULL)
    .cn_map(lapply(seq_along(at), one))
  }
  tryCatch(scan(), error = function(e) {
    message("country names: reading ", path, " as bytes failed (",
            conditionMessage(e), ")")
    .cn_empty()
  })
}

# Same list via netCDF attributes. Usually empty for the mask file because the
# attribute is too large for ncdf4, but it is the cheap route whenever a file
# does return it.
.cn_from_ncdf4 <- function(path) {
  if (!requireNamespace("ncdf4", quietly = TRUE)) return(.cn_empty())
  scan <- function() {
    nc <- ncdf4::nc_open(path)
    on.exit(ncdf4::nc_close(nc))
    flat <- function(al) vapply(al, function(a)
      paste0(a$values, collapse = " "), character(1))
    atts <- c(unlist(lapply(nc$attr, flat)),
              unlist(lapply(nc$var, function(v) flat(v$attrs))))
    .cn_parse_list(atts[grepl("[0-9]{1,4} - [A-Z]{2}", atts)])
  }
  tryCatch(scan(), error = function(e) .cn_empty(), warning = function(w) .cn_empty())
}

# The mask file, as the gap-fill stage locates it.
.cn_mask_file <- function(mask_file = NULL) {
  if (!is.null(mask_file) && length(mask_file) == 1 && !is.na(mask_file) &&
      file.exists(mask_file)) return(mask_file)
  dir <- .cn_setting("CROPGRIDS_DIR")
  if (is.na(dir) || !nzchar(dir) || !dir.exists(dir)) return(NA_character_)
  f <- list.files(dir, pattern = "Countries_[0-9]+[.]nc$", full.names = TRUE,
                  recursive = TRUE)
  if (!length(f)) NA_character_ else f[1]
}

.cn_read_cache <- function(path) {
  d <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, colClasses =
                                  c("character", "character"),
                                fileEncoding = "UTF-8"),
                error = function(e) NULL, warning = function(w) NULL)
  if (is.null(d) || !all(c("code", "name") %in% names(d))) return(.cn_empty())
  keep <- nzchar(d$code) & nzchar(d$name)
  stats::setNames(enc2utf8(d$name[keep]), d$code[keep])
}

# FALSE when the cache cannot be written (read-only checkout): the caller keeps
# the names it just read and simply has no cache for next time.
.cn_write_cache <- function(map, path) {
  write_it <- function() {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    con <- file(path, open = "wt", encoding = "UTF-8")
    on.exit(close(con))
    utils::write.csv(data.frame(code = names(map), name = unname(map)), con,
                     row.names = FALSE)
    TRUE
  }
  isTRUE(tryCatch(write_it(), error = function(e) FALSE,
                  warning = function(w) FALSE))
}

# Code -> name map for the country grid. Tries, in this order: the cache in
# GAP_DIR, the mask file's netCDF attributes, a byte-level read of the mask
# file; what the last two find is written to the cache. mask_file defaults to
# Countries_<year>.nc under CROPGRIDS_DIR, cache to COUNTRY_CODES_FILE. An
# empty map means the callers have to label cells by number.
country_code_map <- function(mask_file = NULL, cache = NULL, verbose = TRUE) {
  say <- if (isTRUE(verbose)) message else function(...) invisible(NULL)
  if (is.null(cache)) cache <- .cn_setting("COUNTRY_CODES_FILE")
  if (!is.na(cache) && nzchar(cache) && file.exists(cache)) {
    cached <- .cn_read_cache(cache)
    if (length(cached)) {
      say("country names: ", length(cached), " codes from ", cache)
      return(cached)
    }
    say("country names: ", cache, " is unreadable, reading the mask file again")
  }
  mask <- .cn_mask_file(mask_file)
  map <- .cn_empty()
  via <- NA_character_
  if (!is.na(mask)) {
    map <- .cn_from_ncdf4(mask)
    if (length(map)) via <- "netCDF attributes"
    if (!length(map)) {
      map <- .cn_from_bytes(mask)
      if (length(map)) via <- "byte-level read of its country list"
    }
  }
  if (!length(map)) {
    say("country names: none found",
        if (is.na(mask)) " (no Countries_<year>.nc under CROPGRIDS_DIR)"
        else paste0(" (none readable in ", basename(mask), ")"),
        " - cells are labelled country <code>")
    return(.cn_empty())
  }
  say("country names: ", length(map), " codes from ", basename(mask), " (", via,
      ")")
  if (!is.na(cache) && nzchar(cache))
    say(if (.cn_write_cache(map, cache)) paste0("country names: cached at ", cache)
        else paste0("country names: could not write ", cache,
                    " (regenerated on the next run)"))
  map
}
