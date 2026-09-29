#' ---
#' title: "test_era5land_download_helpers"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Tests for era5land_download_helpers.R: date-range resolution, checkpoint
#' read/write, and CDS request builders. Does NOT test the actual
#' `ecmwfr::wf_request()` call inside `download_one_month()` - both required
#' CDS licences are still pending acceptance (see 01_download_era5land.R's
#' header), so no live-request test exists yet. Add one once a licence is
#' accepted: stage a single known month with `transfer = FALSE` and check the
#' response, per the plan's Stage 4 verification step. `download_one_month()`'s
#' file-exists-skip branch is tested here since it needs no network access.
#'
#' Run from the repo root:
#'   Rscript -e 'testthat::test_file("Scripts/forecasting/covariates/climate/utils/test_era5land_download_helpers.R")'
#'
#' Timeline:
#' ========
#' 28-09-2026: Created alongside era5land_download_helpers.R.

suppressPackageStartupMessages({
  library(testthat)
})

# ---- Locate project root ---------------------------------------------------
withr::local_dir(rprojroot::find_root(rprojroot::has_file("renv.lock")))

source("Scripts/forecasting/covariates/climate/utils/era5land_download_helpers.R")

test_that("month_sequence spans first-of-month dates inclusive", {
  months <- month_sequence(as.Date("2024-01-15"), as.Date("2024-03-05"))

  expect_equal(months, as.Date(c("2024-01-01", "2024-02-01", "2024-03-01")))
})

test_that("month_sequence rejects a reversed range", {
  expect_error(month_sequence(as.Date("2024-03-01"), as.Date("2024-01-01")), "date_start")
})

test_that("month_sequence handles a single-month range", {
  expect_equal(month_sequence(as.Date("2024-06-01"), as.Date("2024-06-30")), as.Date("2024-06-01"))
})

test_that("read_checkpoint returns an empty, correctly-typed tibble when the file is missing", {
  empty <- read_checkpoint(withr::local_tempfile())

  expect_equal(nrow(empty), 0)
  expect_equal(names(empty), c("source", "year_month", "downloaded_at"))
  expect_s3_class(empty$year_month, "Date")
})

test_that("read_checkpoint round-trips a written checkpoint", {
  path <- withr::local_tempfile(fileext = ".csv")
  written <- tibble::tibble(
    source = c("daily_mean", "precip"),
    year_month = as.Date(c("2024-01-01", "2024-02-01")),
    downloaded_at = Sys.time()
  )
  readr::write_csv(written, path)

  round_tripped <- read_checkpoint(path)

  expect_equal(round_tripped$source, written$source)
  expect_equal(round_tripped$year_month, written$year_month)
})

test_that("record_checkpoint appends a new (source, year_month) pair", {
  empty <- read_checkpoint(withr::local_tempfile())
  updated <- record_checkpoint(empty, "daily_mean", as.Date("2024-01-01"))

  expect_equal(nrow(updated), 1)
  expect_equal(updated$source, "daily_mean")
  expect_equal(updated$year_month, as.Date("2024-01-01"))
})

test_that("record_checkpoint replaces, not duplicates, an existing (source, year_month) pair", {
  empty <- read_checkpoint(withr::local_tempfile())
  once <- record_checkpoint(empty, "daily_mean", as.Date("2024-01-01"))
  Sys.sleep(0.01)
  twice <- record_checkpoint(once, "daily_mean", as.Date("2024-01-01"))

  expect_equal(nrow(twice), 1)
  expect_gt(twice$downloaded_at, once$downloaded_at)
})

test_that("months_to_process returns everything when the checkpoint is empty", {
  empty <- read_checkpoint(withr::local_tempfile())
  all_months <- month_sequence(as.Date("2024-01-01"), as.Date("2024-06-01"))

  expect_equal(months_to_process(all_months, empty, "daily_mean"), all_months)
})

test_that("months_to_process skips fully-done months outside the trailing overwrite window", {
  empty <- read_checkpoint(withr::local_tempfile())
  all_months <- month_sequence(as.Date("2024-01-01"), as.Date("2024-06-01"))

  checkpoint <- empty
  for (m in all_months) {
    checkpoint <- record_checkpoint(checkpoint, "daily_mean", as.Date(m, origin = "1970-01-01"))
  }

  needed <- months_to_process(all_months, checkpoint, "daily_mean")

  # Only the trailing window (last `trailing_overwrite_months` months) should
  # still need reprocessing; everything else is done and outside the window.
  expect_equal(needed, tail(all_months, trailing_overwrite_months))
})

test_that("months_to_process re-includes a month done for a different source", {
  empty <- read_checkpoint(withr::local_tempfile())
  checkpoint <- record_checkpoint(empty, "precip", as.Date("2024-01-01"))
  all_months <- as.Date("2024-01-01")

  expect_equal(months_to_process(all_months, checkpoint, "daily_mean"), all_months)
})

test_that("build_temp_request produces the confirmed-working field set and a full day list", {
  req <- build_temp_request(as.Date("2024-02-01"), "daily_mean", "temp_daily_mean_2024_02.nc")

  expect_equal(req$dataset_short_name, "derived-era5-land-daily-statistics")
  expect_equal(req$variable, "2m_temperature")
  expect_equal(req$year, "2024")
  expect_equal(req$month, "02")
  expect_equal(length(req$day), 29)  # 2024 is a leap year
  expect_equal(req$day[1], "01")
  expect_equal(req$day[29], "29")
  expect_equal(req$daily_statistic, "daily_mean")
  expect_equal(req$area, request_area)
  expect_equal(req$target, "temp_daily_mean_2024_02.nc")
})

test_that("build_temp_request uses the right day count for a non-leap February", {
  req <- build_temp_request(as.Date("2023-02-01"), "daily_mean", "x.nc")

  expect_equal(length(req$day), 28)
})

test_that("build_precip_request produces the confirmed-working field set", {
  req <- build_precip_request(as.Date("2024-02-01"), "precip_2024_02.nc")

  expect_equal(req$dataset_short_name, "reanalysis-era5-land-monthly-means")
  expect_equal(req$variable, "total_precipitation")
  expect_equal(req$product_type, "monthly_averaged_reanalysis")
  expect_equal(req$year, "2024")
  expect_equal(req$month, "02")
  expect_equal(req$time, "00:00")
  expect_equal(req$target, "precip_2024_02.nc")
})

test_that("request_area covers the full longitude range (no antimeridian handling needed)", {
  expect_equal(request_area[2], -180)
  expect_equal(request_area[4], 180)
})

test_that("temp_statistics covers exactly mean, minimum and maximum", {
  expect_setequal(names(temp_statistics), c("daily_mean", "daily_minimum", "daily_maximum"))
})

test_that("download_one_month skips cleanly when the file already exists, no network call", {
  scratch_dir <- withr::local_tempdir()
  target <- "already_here.nc"
  file.create(file.path(scratch_dir, target))

  testthat::local_mocked_bindings(
    wf_request = function(...) stop("wf_request() should not be called when the file already exists"),
    .package = "ecmwfr"
  )

  request <- list(target = target)

  expect_true(download_one_month(request, scratch_dir))
})

test_that("download_one_month returns FALSE and warns, not aborts, on a request failure", {
  scratch_dir <- withr::local_tempdir()

  testthat::local_mocked_bindings(
    wf_request = function(...) stop("simulated CDS failure"),
    .package = "ecmwfr"
  )

  request <- list(target = "will_fail.nc")

  expect_warning(result <- download_one_month(request, scratch_dir), "simulated CDS failure")
  expect_false(result)
})

test_that("download_one_month unwraps a zip delivered in place of the requested .nc", {
  # reanalysis-era5-land-monthly-means confirmed (live download, 2026-09-28)
  # to deliver a .zip containing one .nc regardless of the requested
  # data_format - simulate that here rather than hitting the network.
  scratch_dir <- withr::local_tempdir()
  inner_name <- "data_stream-moda.nc"
  inner_content <- "pretend netcdf bytes"

  testthat::local_mocked_bindings(
    wf_request = function(request, path, ...) {
      writeLines(inner_content, file.path(path, inner_name))
      zip_path <- file.path(path, "precip_2024_02.zip")
      withr::with_dir(path, utils::zip(zip_path, inner_name, flags = "-q"))
      file.remove(file.path(path, inner_name))
      zip_path
    },
    .package = "ecmwfr"
  )

  request <- list(target = "precip_2024_02.nc")
  result <- download_one_month(request, scratch_dir)

  expect_true(result)
  expect_true(file.exists(file.path(scratch_dir, "precip_2024_02.nc")))
  expect_false(file.exists(file.path(scratch_dir, "precip_2024_02.zip")))
  expect_equal(readLines(file.path(scratch_dir, "precip_2024_02.nc")), inner_content)
})

test_that("unwrap_zip_download aborts on a zip with more than one file", {
  scratch_dir <- withr::local_tempdir()
  withr::with_dir(scratch_dir, {
    file.create("a.txt", "b.txt")
    utils::zip("multi.zip", c("a.txt", "b.txt"), flags = "-q")
  })
  dest <- file.path(scratch_dir, "multi.nc")
  file.rename(file.path(scratch_dir, "multi.zip"), file.path(scratch_dir, "multi.zip"))

  expect_error(unwrap_zip_download(dest), "exactly one file")
})
