# Tests for aggregate_weighted_to_halfdegree() in fertilizer_scaling_isimip4_functions.R
# 4 x 2 fine cells -> 2 x 1 coarse cells with factor 2.
fine_lon <- c(0.125, 0.375, 0.625, 0.875)
fine_lat <- c(0.125, 0.375)

test_that("rates are weighted by harvested area within each block", {
  rate   <- matrix(c(100, 200, 0, 50,   300, 0, 0, 0), nrow = 4)
  weight <- matrix(c(  1,   3, 0,  2,     1, 0, 0, 0), nrow = 4)
  out <- aggregate_weighted_to_halfdegree(rate, weight, fine_lon, fine_lat, factor = 2)
  expect_equal(out$data[1, 1], (100 * 1 + 200 * 3 + 300 * 1) / 5)
  expect_equal(out$data[2, 1], 50)
  expect_equal(out$weight, matrix(c(5, 2), 2, 1))
  expect_equal(out$lon, c(0.25, 0.75))
  expect_equal(out$lat, 0.25)
})

# Each matrix below has one column per fine lat row; within a column the first
# two entries are block 1 (lon 1-2) and the last two are block 2 (lon 3-4).
test_that("a block with no harvested area takes the unweighted mean of its valid rates", {
  # Block 1: rates 10, 20, -1 (off land), 30; block 2: all zero rates.
  rate   <- matrix(c(10, 20, 0, 0,   -1, 30, 0, 0), nrow = 4)
  weight <- matrix(0, 4, 2)
  out <- aggregate_weighted_to_halfdegree(rate, weight, fine_lon, fine_lat, factor = 2)
  expect_equal(out$data[1, 1], 20)
  expect_equal(out$data[2, 1], 0)
  expect_equal(out$weight, matrix(c(0, 0), 2, 1))
})

test_that("the unweighted fallback ignores NA and off-land sub-cells", {
  rate   <- matrix(c(10, NA, 0, 0,   -1, 50, 0, 0), nrow = 4)
  weight <- matrix(c(-1, -1, 0, 0,   -1, 0, 0, 0), nrow = 4)
  out <- aggregate_weighted_to_halfdegree(rate, weight, fine_lon, fine_lat, factor = 2)
  expect_equal(out$data[1, 1], 30)
})

test_that("a zero-area sub-cell's rate does not enter a block that has harvested area", {
  rate   <- matrix(c(100, 200, 0, 0,   50, 0, 0, 0), nrow = 4)
  weight <- matrix(c(  1,   3, 0, 0,    0, 0, 0, 0), nrow = 4)
  out <- aggregate_weighted_to_halfdegree(rate, weight, fine_lon, fine_lat, factor = 2)
  expect_equal(out$data[1, 1], (100 * 1 + 200 * 3) / 4)
  expect_equal(out$weight[1, 1], 4)
})

test_that("blocks with no valid rate at all are NA, and ocean (-1) carries no weight", {
  rate   <- matrix(c(-1, -1, NA, NA,   -1, -1, 0, 0), nrow = 4)
  weight <- matrix(c(-1, -1, 0, 0,   -1, -1, 0, 0), nrow = 4)
  out <- aggregate_weighted_to_halfdegree(rate, weight, fine_lon, fine_lat, factor = 2)
  expect_true(is.na(out$data[1, 1]))
  expect_equal(out$data[2, 1], 0)
  expect_equal(out$weight, matrix(c(0, 0), 2, 1))
})

test_that("applied N mass is conserved", {
  set.seed(1)
  rate <- matrix(runif(8, 0, 200), 4)
  weight <- matrix(runif(8, 0, 10), 4)
  out <- aggregate_weighted_to_halfdegree(rate, weight, fine_lon, fine_lat, factor = 2)
  expect_equal(sum(out$data * out$weight, na.rm = TRUE), sum(rate * weight))
})

test_that("positive area without a valid rate is an error", {
  rate <- matrix(c(NA, 0, 0, 0, 0, 0, 0, 0), 4)
  weight <- matrix(c(5, 0, 0, 0, 0, 0, 0, 0), 4)
  expect_error(aggregate_weighted_to_halfdegree(rate, weight, fine_lon, fine_lat, factor = 2),
               "positive weight but no valid rate")
})

test_that("wrongly shaped input is an error", {
  m <- matrix(1, 4, 2)
  expect_error(aggregate_weighted_to_halfdegree(m, matrix(1, 2, 4), fine_lon, fine_lat, factor = 2),
               "same dims")
  expect_error(aggregate_weighted_to_halfdegree(array(1, c(4, 2, 1)), array(1, c(4, 2, 1)),
                                                fine_lon, fine_lat, factor = 2),
               "2-D")
  expect_error(aggregate_weighted_to_halfdegree(m, m, fine_lon[-1], fine_lat, factor = 2),
               "lon/lat lengths")
})

test_that("ocean (-1) cells mixed with land cells do not affect the block mean", {
  rate   <- matrix(c(-1, 100, 0, 0,   200, -1, 0, 0), nrow = 4)
  weight <- matrix(c(-1,   1, 0, 0,     3, -1, 0, 0), nrow = 4)
  out <- aggregate_weighted_to_halfdegree(rate, weight, fine_lon, fine_lat, factor = 2)
  expect_equal(out$data[1, 1], (100 * 1 + 200 * 3) / 4)
  # Block 2 has no harvested area and all its rates are 0 (unweighted fallback).
  expect_equal(out$data[2, 1], 0)
  expect_equal(out$weight, matrix(c(4, 0), 2, 1))
})

test_that("descending input latitude is flipped to ascending", {
  # Rate and weight vary by latitude row, so a missed flip shows in data and weight.
  rate <- matrix(rep(c(10, 20, 30, 40), each = 4), 4)
  weight <- matrix(rep(c(1, 2, 3, 4), each = 4), 4)
  lat_desc <- c(0.375, 0.125, -0.125, -0.375)
  out <- aggregate_weighted_to_halfdegree(rate, weight, fine_lon, lat_desc, factor = 2)
  expect_equal(out$lat, c(-0.25, 0.25))
  expect_equal(out$data, matrix(c(250 / 7, 250 / 7, 50 / 3, 50 / 3), 2, 2))
  expect_equal(out$weight, matrix(c(14, 14, 6, 6), 2, 2))
})

test_that("the unweighted fallback lands in the right row for descending input latitude", {
  rate <- matrix(rep(c(10, 20, 30, 40), each = 4), 4)
  weight <- matrix(0, 4, 4)
  lat_desc <- c(0.375, 0.125, -0.125, -0.375)
  out <- aggregate_weighted_to_halfdegree(rate, weight, fine_lon, lat_desc, factor = 2)
  expect_equal(out$lat, c(-0.25, 0.25))
  expect_equal(out$data, matrix(c(35, 35, 15, 15), 2, 2))
  expect_equal(out$weight, matrix(0, 2, 2))
})
