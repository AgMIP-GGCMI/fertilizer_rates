# Tests for fill_missing_national() and load_country_mask() in
# fertilizer_scaling_isimip4_functions.R: the national (or global) mean that
# replaces the NAs ISIMIP's unfilled crop series leave behind, the fill_flag
# provenance codes, and the country grid loader. Pure R, no input files needed.

# 6 lon x 3 lat grid, three countries in columns 1-2 and sea in column 3.
fill_setup <- function(years = 1850:1852) {
  lon <- seq(-179.75, by = 0.5, length.out = 6)
  lat <- seq(-89.75, by = 0.5, length.out = 3)
  country <- matrix(c(156, 156, 4, 4, 840, 840,
                      156, 156, 4, 4, 840, 840,
                      rep(NA_real_, 6)), nrow = 6)
  base <- matrix(c(100, 120, 80, 60, 70, 90,
                   110, 130, 70, 50, 75, 95,
                   rep(NA_real_, 6)), nrow = 6)
  weight <- matrix(c(1e5, 3e5, 0, 2e5, 0, 0,
                     1e5, 3e5, 0, 2e5, 0, 0,
                     rep(0, 6)), nrow = 6)
  list(lon = lon, lat = lat, country = country, base = base, weight = weight,
       years = years, nt = length(years))
}

# A field with own values at [1,1], [2,1] (country 156) and [4,1] (country 4),
# NA on the rest of the land. Per year k, the own values are 10, 20 and 40
# multiplied by value: area-weighted means are 17.5 (156), 40 (4) and 25 global.
fill_field <- function(x, value = 1) {
  scaled <- array(NA_real_, dim = c(6, 3, x$nt))
  scaled[1, 1, ] <- 10 * value
  scaled[2, 1, ] <- 20 * value
  scaled[4, 1, ] <- 40 * value
  scaled
}

test_that("land holes get the national mean, flagged; sea stays NA", {
  x <- fill_setup()
  r <- fill_missing_national(fill_field(x), x$base, x$country, x$weight)

  # Area weighting, not a plain mean: 17.5, not 15 (1x10 + 3x20 over 1 + 3).
  expect_equal(r$data[1, 2, ], rep(17.5, x$nt))
  expect_equal(r$data[2, 2, ], rep(17.5, x$nt))
  expect_equal(r$flag[1, 2, ], rep(1L, x$nt))
  # Country 4's only usable cell is [4,1] = 40 (the one at [3,1] has weight 0).
  expect_equal(r$data[3, 1, ], rep(40, x$nt))
  expect_equal(r$data[4, 2, ], rep(40, x$nt))
  expect_equal(r$flag[3, 1, ], rep(1L, x$nt))
  # The United States has no own scaled cell: the global mean 25 covers it.
  expect_equal(r$data[5, 1, ], rep(25, x$nt))
  expect_equal(r$flag[5, 1, ], rep(2L, x$nt))
  expect_equal(r$flag[6, 2, ], rep(2L, x$nt))

  # Own values stand, flagged 0; the sea column has no base rate and stays NA.
  expect_equal(r$data[1, 1, ], rep(10, x$nt))
  expect_equal(r$flag[1, 1, ], rep(0L, x$nt))
  expect_true(all(is.na(r$data[, 3, ])))
  expect_equal(as.vector(r$flag[, 3, ]), rep(0L, 6 * x$nt))
  # Nothing is left NA on land.
  expect_equal(sum(is.na(r$data)), sum(is.na(x$base)) * x$nt)
})

test_that("the fill follows each year's own mean, not one average for the record", {
  x <- fill_setup(years = c(1850, 2020))
  scaled <- fill_field(x)
  scaled[1:2, 1, 1] <- 0                  # floor era: country 156's cells are at zero in 1850
  r <- fill_missing_national(scaled, x$base, x$country, x$weight)

  expect_equal(r$data[1, 2, 1], 0)        # a zero mean fills zero, not the global mean
  expect_equal(r$flag[1, 2, 1], 1L)
  expect_equal(r$data[1, 2, 2], 17.5)     # the modern fill is the modern mean
  expect_equal(r$data[5, 1, ], c(40 * 2 / 6, 25))   # the global mean of each year
})

test_that("a field without holes is returned unchanged", {
  x <- fill_setup()
  scaled <- fill_field(x)
  scaled[is.na(scaled)] <- 7
  r <- fill_missing_national(scaled, x$base, x$country, x$weight)

  expect_identical(r$data, scaled)
  expect_identical(r$flag, array(0L, dim(scaled)))
})

test_that("a year with no own value at all is left alone", {
  x <- fill_setup(years = 1850:1851)
  scaled <- fill_field(x)
  scaled[, , 1] <- NA
  r <- fill_missing_national(scaled, x$base, x$country, x$weight)

  expect_true(all(is.na(r$data[, , 1])))
  expect_equal(r$flag[, , 1], matrix(0L, 6, 3))
  expect_equal(r$data[1, 2, 2], 17.5)   # the next year is still filled
})

test_that("only cells the base map has a rate for may be filled", {
  x <- fill_setup()
  # A mask gap (NA) and a non-positive code (ocean in the mask's convention)
  # both fall back to the global mean, because no country is left to average.
  x$country[6, 1] <- NA
  x$country[5, 1] <- 0
  r <- fill_missing_national(fill_field(x), x$base, x$country, x$weight)

  expect_equal(r$data[6, 1, ], rep(25, x$nt))
  expect_equal(r$flag[6, 1, ], rep(2L, x$nt))
  expect_equal(r$data[5, 1, ], rep(25, x$nt))
  expect_equal(r$flag[5, 1, ], rep(2L, x$nt))
})

test_that("weights that cannot carry an average are ignored", {
  x <- fill_setup()
  x$weight[2, 1] <- NA      # the 3x-weighted cell of country 156 drops out of it
  x$weight[4, 1] <- -1      # and a negative weight cannot pull a mean down
  r <- fill_missing_national(fill_field(x), x$base, x$country, x$weight)

  expect_equal(r$data[1, 2, ], rep(10, x$nt))     # country 156: its one weighted cell
  expect_equal(r$flag[1, 2, ], rep(1L, x$nt))
  expect_equal(r$data[3, 1, ], rep(10, x$nt))     # country 4 has no weighted cell left
  expect_equal(r$flag[3, 1, ], rep(2L, x$nt))     # so the global mean covers it
})

test_that("grids that do not match are refused", {
  x <- fill_setup()
  bad <- x$base[1:5, ]
  expect_error(fill_missing_national(fill_field(x), bad, x$country, x$weight),
               "must match scaled's grid")
})

test_that("fill_flag codes and their meanings agree", {
  codes <- fill_flag_values()
  expect_equal(codes, c(0L, 1L, 2L))
  expect_equal(length(strsplit(fill_flag_meanings(), " ")[[1]]), length(codes))
})

test_that("load_country_mask reads the cached grid and matches it to the base map", {
  x <- fill_setup()
  dir <- withr::local_tempdir()
  file <- file.path(dir, "country_mask_0p5deg.rds")
  m <- x$country
  attr(m, "lon") <- x$lon
  attr(m, "lat") <- x$lat
  saveRDS(m, file)
  # What fill_missing_national() needs: a matrix on the base-map grid, not the
  # flattened vector a bare as.integer() would return.
  expected <- matrix(as.integer(x$country), nrow = 6, ncol = 3)

  code <- load_country_mask(file, x$lon, x$lat)
  expect_identical(dim(code), c(6L, 3L))
  expect_identical(code, expected)

  # A mask running north to south is flipped to the base map's ascending lat.
  ms <- x$country[, rev(seq_len(ncol(x$country))), drop = FALSE]
  attr(ms, "lon") <- x$lon
  attr(ms, "lat") <- rev(x$lat)
  flipped <- file.path(dir, "descending.rds")
  saveRDS(ms, flipped)
  expect_identical(load_country_mask(flipped, x$lon, x$lat), expected)

  # Wrong grids, wrong content and a missing file are all refused.
  expect_error(load_country_mask(file, x$lon + 0.5, x$lat), "lon differs")
  expect_error(load_country_mask(file, x$lon, x$lat + 0.5), "lat differs")
  attr(m, "lat") <- NULL
  saveRDS(m, file)
  expect_error(load_country_mask(file, x$lon, x$lat), "no lon/lat attributes")
  saveRDS(as.vector(x$country), file)
  expect_error(load_country_mask(file, x$lon, x$lat), "not a matrix")
  expect_error(load_country_mask(file.path(dir, "absent.rds"), x$lon, x$lat),
               "Input file does not exist")
})
