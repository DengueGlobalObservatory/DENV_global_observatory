#' ---
#' title: "test_zonal_aggregate_helpers"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Tests for zonal_aggregate_helpers.R using small synthetic rasters and
#' polygons (no network, no ERA5 downloads): weighted vs area-weighted means,
#' both fallbacks, population alignment conserving counts, file-name parsing,
#' layer-date checks, and the incremental month selection. Also loads the real
#' country polygons and checks all 83 enabled countries resolve.
#'
#' Run from the repo root:
#'   Rscript -e 'testthat::test_file("Scripts/forecasting/covariates/climate/utils/test_zonal_aggregate_helpers.R")'
#'
#' Timeline:
#' ========
#' 29-09-2026: Created alongside zonal_aggregate_helpers.R.

suppressPackageStartupMessages({
  library(testthat)
  library(dplyr)
})

withr::local_dir(rprojroot::find_root(rprojroot::has_file("renv.lock")))

source("Scripts/forecasting/covariates/climate/utils/zonal_aggregate_helpers.R")

# 4x4 degree grid, 1-degree cells, lon 0..4 / lat 0..4.
make_grid <- function(vals, nlyr = 1) {
  r <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 4, nlyrs = nlyr, crs = "EPSG:4326")
  terra::values(r) <- vals
  r
}

box_poly <- function(iso3, xmin, xmax, ymin, ymax) {
  sf::st_sf(iso3 = iso3, geometry = sf::st_sfc(sf::st_polygon(list(
    matrix(c(xmin, ymin, xmax, ymin, xmax, ymax, xmin, ymax, xmin, ymin), ncol = 2, byrow = TRUE)
  )), crs = 4326))
}

test_that("population weighting pulls the mean toward populated cells", {
  # Country covers the whole grid; value 10 in left half, 20 in right half.
  vals <- rep(c(10, 10, 20, 20), times = 4)
  pop <- make_grid(rep(c(9, 9, 1, 1), times = 4))
  polys <- box_poly("AAA", 0, 4, 0, 4)

  res <- extract_country_values(make_grid(vals), polys, pop)

  expect_equal(res$value_unwt, 15)
  expect_equal(res$value, 11)
  expect_false(res$wt_fallback)
  expect_false(res$filled)
})

test_that("multi-layer input returns one row per country and layer, in order", {
  polys <- rbind(box_poly("AAA", 0, 2, 0, 4), box_poly("BBB", 2, 4, 0, 4))
  r <- make_grid(c(rep(1, 16), rep(2, 16), rep(3, 16)), nlyr = 3)
  pop <- make_grid(1)

  res <- extract_country_values(r, polys, pop)

  expect_equal(nrow(res), 6)
  expect_equal(res$layer[res$iso3 == "AAA"], 1:3)
  expect_equal(res$value[res$iso3 == "AAA"], c(1, 2, 3))
})

test_that("zero population falls back to the unweighted mean and is flagged", {
  polys <- box_poly("AAA", 0, 4, 0, 4)
  res <- extract_country_values(make_grid(c(rep(10, 8), rep(20, 8))), polys, make_grid(0))

  expect_equal(res$value, 15)
  expect_true(res$wt_fallback)
})

test_that("an all-NA polygon is gap-filled from neighbours and flagged", {
  vals <- rep(10, 16)
  vals[6] <- NA  # single sea cell (row 2, col 2)
  # Polygon sits entirely inside that one NA cell (lon 1-2, lat 2-3).
  polys <- box_poly("AAA", 1.2, 1.8, 2.2, 2.8)

  res <- extract_country_values(make_grid(vals), polys, make_grid(1))

  expect_equal(res$value_unwt, 10)
  expect_true(res$filled)
})

test_that("a polygon with no valid data even after filling stays NA", {
  polys <- box_poly("AAA", 1.2, 1.8, 2.2, 2.8)
  res <- extract_country_values(make_grid(rep(NA_real_, 16)), polys, make_grid(1))

  expect_true(is.na(res$value))
})

test_that("align_population conserves counts when shifting by half a cell", {
  pop <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1, ymin = 0, ymax = 1, crs = "EPSG:4326")
  terra::values(pop) <- 1
  tmpl <- terra::rast(nrows = 11, ncols = 11, xmin = -0.05, xmax = 1.05, ymin = -0.05, ymax = 1.05, crs = "EPSG:4326")
  terra::values(tmpl) <- 0

  aligned <- align_population(pop, tmpl)

  expect_equal(terra::global(aligned, "sum")[[1]], 100, tolerance = 0.01)
  expect_false(anyNA(terra::values(aligned)))
})

test_that("parse_era5_filename reads temperature and precipitation names", {
  t <- parse_era5_filename("cache/temp_daily_minimum_2021_03.nc")
  expect_equal(t$source, "temp_daily_minimum")
  expect_equal(t$year_month, as.Date("2021-03-01"))

  p <- parse_era5_filename("precip_2019_12.nc")
  expect_equal(p$source, "precip")
  expect_equal(p$year_month, as.Date("2019-12-01"))

  expect_error(parse_era5_filename("temp_bad.nc"), "Unrecognised")
})

test_that("layer_dates gives one date per day and rejects a wrong layer count", {
  d <- layer_dates(as.Date("2020-02-01"), 29)
  expect_equal(d[c(1, 29)], as.Date(c("2020-02-01", "2020-02-29")))
  expect_error(layer_dates(as.Date("2020-02-01"), 28), "Expected 29")
})

test_that("months_to_extract picks new months, incomplete months and the overwrite window", {
  avail <- as.Date(c("2026-01-01", "2026-02-01", "2026-03-01", "2026-04-01", "2026-05-01"))
  done <- tibble::tibble(
    year_month = rep(avail[1:4], each = 2),
    iso3 = rep(c("AAA", "BBB"), times = 4)
  )

  # All countries done for Jan-Apr; May is new; overwrite window of 2 = Apr, May.
  expect_equal(months_to_extract(avail, done, c("AAA", "BBB"), 2L), avail[4:5])

  # A country added to the config re-triggers every month.
  expect_equal(months_to_extract(avail, done, c("AAA", "BBB", "CCC"), 2L), avail)

  # Nothing on disk yet -> nothing to do.
  expect_length(months_to_extract(as.Date(character()), done, "AAA", 2L), 0)
})

test_that("read_era5_raster assigns WGS84 when the raster has no CRS", {
  f <- withr::local_tempfile(fileext = ".tif")
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2, vals = 1:4)
  terra::writeRaster(r, f)
  expect_match(terra::crs(read_era5_raster(f), describe = TRUE)$code, "4326")
})

test_that("load_country_polygons resolves all enabled countries, one row each", {
  polys <- load_country_polygons("pages/country/country-config.csv")

  expect_equal(nrow(polys), 83)
  expect_equal(anyDuplicated(polys$iso3), 0)
  expect_true(all(c("GUF", "GLP", "MTQ", "REU", "ATG") %in% polys$iso3))
})
