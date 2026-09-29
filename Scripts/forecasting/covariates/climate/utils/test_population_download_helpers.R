#' ---
#' title: "test_population_download_helpers"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Tests for population_download_helpers.R. Covers resolve_gpw_year()'s
#' nearest-year mapping exhaustively (every calendar year from 1998 to 2030,
#' checked against Katie's own stated examples: 2003-2007 -> 2005,
#' 2008-2012 -> 2010, everything from 2018 onward -> 2020) and
#' download_gpw_population()'s input validation. Does not test an actual
#' download - geodata::population()'s own network call isn't mocked here;
#' see the plan's Stage 5 verification note for the real-download check.
#'
#' Run from the repo root:
#'   Rscript -e 'testthat::test_file("Scripts/forecasting/covariates/climate/utils/test_population_download_helpers.R")'
#'
#' Timeline:
#' ========
#' 29-09-2026: Created alongside population_download_helpers.R.

suppressPackageStartupMessages({
  library(testthat)
})

withr::local_dir(rprojroot::find_root(rprojroot::has_file("renv.lock")))

source("Scripts/forecasting/covariates/climate/utils/population_download_helpers.R")

test_that("resolve_gpw_year matches Katie's stated examples exactly", {
  expect_true(all(resolve_gpw_year(2003:2007) == 2005))
  expect_true(all(resolve_gpw_year(2008:2012) == 2010))
  expect_true(all(resolve_gpw_year(2018:2026) == 2020))
})

test_that("resolve_gpw_year clamps every year from 2018 onward to 2020, indefinitely", {
  expect_true(all(resolve_gpw_year(c(2018, 2020, 2026, 2050, 2100)) == 2020))
})

test_that("resolve_gpw_year rounds every year in 1998-2030 to a valid gpw_years value", {
  years <- 1998:2030
  mapped <- resolve_gpw_year(years)

  expect_true(all(mapped %in% gpw_years))
  expect_length(mapped, length(years))
})

test_that("resolve_gpw_year has no ties at any integer year (bins are unambiguous)", {
  # For every integer year, exactly one gpw_years value should be strictly
  # closest - i.e. rounding is well defined, not an artifact of which.min()
  # picking the first of several equally-close candidates.
  for (y in 1998:2030) {
    dists <- sort(abs(y - gpw_years))
    expect_false(dists[1] == dists[2], info = paste("year", y))
  }
})

test_that("resolve_gpw_year is symmetric around each milestone year", {
  for (mid in gpw_years) {
    expect_equal(resolve_gpw_year(mid - 2), resolve_gpw_year(mid + 2))
  }
})

test_that("resolve_gpw_year rejects non-numeric input", {
  expect_error(resolve_gpw_year("2020"), "numeric")
})

test_that("download_gpw_population rejects a year outside gpw_years", {
  expect_error(download_gpw_population(2021, path = withr::local_tempdir()), "one of")
  expect_error(download_gpw_population(2019, path = withr::local_tempdir()), "one of")
})
