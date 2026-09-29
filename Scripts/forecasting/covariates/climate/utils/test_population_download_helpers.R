#' ---
#' title: "test_population_download_helpers"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Tests for population_download_helpers.R: resolve_wp_year() nearest-year
#' mapping (every year 1998-2035), wp_paths() URL/path construction,
#' aggregate_population() preserving totals, and download_wp_population()
#' reusing a cached file. No test hits the network; the real download check is
#' recorded in the plan's Stage 5 verification note.
#'
#' Run from the repo root:
#'   Rscript -e 'testthat::test_file("Scripts/forecasting/covariates/climate/utils/test_population_download_helpers.R")'
#'
#' Timeline:
#' ========
#' 29-09-2026: Created alongside population_download_helpers.R (GPWv4 version).
#' 29-09-2026: Rewritten for WorldPop.

suppressPackageStartupMessages({
  library(testthat)
})

withr::local_dir(rprojroot::find_root(rprojroot::has_file("renv.lock")))

source("Scripts/forecasting/covariates/climate/utils/population_download_helpers.R")

test_that("resolve_wp_year maps the agreed examples", {
  expect_true(all(resolve_wp_year(1998:2015) == 2015))
  expect_equal(resolve_wp_year(c(2016, 2017, 2018, 2019, 2020, 2021)), c(2015, 2018, 2018, 2018, 2021, 2021))
  expect_equal(resolve_wp_year(c(2022, 2023, 2024, 2025, 2026, 2030)), c(2021, 2024, 2024, 2024, 2024, 2024))
})

test_that("resolve_wp_year always returns a downloaded year", {
  expect_true(all(resolve_wp_year(1998:2035) %in% wp_years))
})

test_that("resolve_wp_year rejects non-numeric input", {
  expect_error(resolve_wp_year("2020"), "numeric")
})

test_that("wp_paths builds the WorldPop URL and cache paths", {
  p <- wp_paths(2021, "cache")

  expect_equal(
    p$url,
    paste0(wp_base_url, "/2021/0_Mosaicked/v1/1km_ua/constrained/global_pop_2021_CN_1km_R2025A_UA_v1.tif")
  )
  expect_equal(p$agg_path, file.path("cache", "worldpop_pop_2021_0p1deg.tif"))
  expect_error(wp_paths(2020, "cache"), "one of")
})

test_that("aggregate_population sums counts and preserves the total", {
  r <- terra::rast(nrows = 24, ncols = 48, vals = rep(1:4, length.out = 24 * 48))
  a <- aggregate_population(r, fact = 12)

  expect_equal(dim(a)[1:2], c(2, 4))
  expect_equal(terra::global(a, "sum")[[1]], terra::global(r, "sum")[[1]])
})

test_that("download_wp_population returns a cached file without any network call", {
  d <- withr::local_tempdir()
  p <- wp_paths(2015, d)
  terra::writeRaster(terra::rast(nrows = 2, ncols = 2, vals = 1:4), p$agg_path)

  r <- download_wp_population(2015, d)
  expect_equal(names(r), "population_count")
  expect_equal(sum(terra::values(r)), 10)
})
