#' ---
#' title: "test_cds_chunk_helpers"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Tests for cds_chunk_helpers.R: chunk planning, file naming and layer
#' positions, request shape, registry round-trip and the submission picker.
#' No network. The CDS API functions are exercised by the live test recorded in
#' the plan doc, not here.
#'
#' Run from the repo root:
#'   Rscript -e 'testthat::test_file("Scripts/forecasting/covariates/climate/utils/test_cds_chunk_helpers.R")'
#'
#' Timeline:
#' ========
#' 03-10-2026: Created alongside cds_chunk_helpers.R.

suppressPackageStartupMessages({
  library(testthat)
  library(dplyr)
  library(magrittr)
})

withr::local_dir(rprojroot::find_root(rprojroot::has_file("renv.lock")))

source("Scripts/forecasting/covariates/climate/utils/era5land_download_helpers.R")
source("Scripts/forecasting/covariates/climate/utils/cds_chunk_helpers.R")

test_that("plan_chunks gives one contiguous chunk per year, newest first", {
  todo <- as.Date(c("2011-03-01", "2011-07-01", "2012-01-01", "2012-02-01", "2026-08-01", "2026-09-01"))
  ch <- plan_chunks(todo)

  expect_equal(ch$year, c(2026, 2012, 2011))
  expect_equal(ch$m1, c(8, 1, 3))
  expect_equal(ch$m2, c(9, 2, 7))
  expect_equal(nrow(plan_chunks(as.Date(character()))), 0)
})

test_that("chunk file names round-trip", {
  f <- chunk_file("temp_daily_mean", 2012, 1, 12)
  expect_equal(f, "temp_daily_mean_2012_01-12.nc")
  expect_equal(parse_chunk_filename(file.path("x", f)), list(source = "temp_daily_mean", year = 2012L, m1 = 1L, m2 = 12L))
  expect_equal(parse_chunk_filename("precip_2026_08-09.nc")$source, "precip")
  expect_error(parse_chunk_filename("precip_2026_08.nc"), "Unrecognised")
})

test_that("chunk_layer_index picks the right days, including a leap year", {
  # 2012 is a leap year: Jan 31 + Feb 29 -> March starts at layer 61.
  expect_equal(chunk_layer_index(as.Date("2012-01-01"), 2012, 1, TRUE), 1:31)
  expect_equal(chunk_layer_index(as.Date("2012-02-01"), 2012, 1, TRUE), 32:60)
  expect_equal(chunk_layer_index(as.Date("2012-03-01"), 2012, 1, TRUE)[1], 61)
  expect_equal(max(chunk_layer_index(as.Date("2012-12-01"), 2012, 1, TRUE)), 366)
  # A partial chunk starting in August.
  expect_equal(chunk_layer_index(as.Date("2026-09-01"), 2026, 8, TRUE), 32:61)
  # Monthly precipitation: one layer per month.
  expect_equal(chunk_layer_index(as.Date("2026-09-01"), 2026, 8, FALSE), 2L)
  expect_error(chunk_layer_index(as.Date("2011-12-01"), 2012, 1, TRUE), "outside")
})

test_that("chunk_n_layers matches the real 2012 file (366 daily layers)", {
  expect_equal(chunk_n_layers(2012, 1, 12, TRUE), 366)
  expect_equal(chunk_n_layers(2011, 1, 12, TRUE), 365)
  expect_equal(chunk_n_layers(2026, 8, 9, FALSE), 2)
})

test_that("request_for_file builds the right dataset and inputs", {
  t <- request_for_file("temp_daily_minimum_2012_01-12.nc")
  expect_equal(t$dataset, "derived-era5-land-daily-statistics")
  expect_equal(t$inputs$daily_statistic, "daily_minimum")
  expect_equal(as.character(t$inputs$month), sprintf("%02d", 1:12))
  expect_equal(t$inputs$year, "2012")
  expect_null(t$inputs$target)

  p <- request_for_file("precip_2026_08-09.nc")
  expect_equal(p$dataset, "reanalysis-era5-land-monthly-means")
  expect_equal(as.character(p$inputs$month), c("08", "09"))
})

test_that("registry round-trips and an absent file reads as empty", {
  path <- file.path(withr::local_tempdir(), "sub", "jobs.csv")
  expect_equal(nrow(read_registry(path)), 0)

  reg <- tibble::tibble(file = "a.nc", job_id = "abc", status = "running", attempts = 2L, submitted_at = "2026-10-03 10:00:00")
  write_registry(reg, path)

  expect_equal(read_registry(path), reg)
})

test_that("pick_submissions respects the cap, disk, active jobs and attempts", {
  needed <- c("a.nc", "b.nc", "c.nc", "d.nc", "e.nc")
  reg <- tibble::tibble(
    file = c("b.nc", "c.nc", "d.nc"),
    job_id = c("1", "2", "3"),
    status = c("running", "failed", "failed"),
    attempts = c(1L, 1L, 3L),
    submitted_at = "x"
  )

  # a.nc free; b.nc active; c.nc failed once (retry ok); d.nc exhausted; e.nc on disk.
  expect_equal(pick_submissions(needed, reg, on_disk = "e.nc", n_free = 5), c("a.nc", "c.nc"))
  expect_equal(pick_submissions(needed, reg, on_disk = "e.nc", n_free = 1), "a.nc")
  expect_length(pick_submissions(needed, reg, on_disk = character(), n_free = 0), 0)
  expect_length(pick_submissions(needed, reg, on_disk = character(), n_free = -1), 0)
})
