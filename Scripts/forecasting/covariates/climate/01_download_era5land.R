#!/usr/bin/env Rscript

#' ---
#' title: "01_download_era5land"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Stage 4: downloads ERA5-Land inputs for every month in range, via `ecmwfr`
#' (functions in utils/era5land_download_helpers.R) - daily temperature
#' (mean/min/max) from `derived-era5-land-daily-statistics`, monthly total
#' precipitation from `reanalysis-era5-land-monthly-means`. Two datasets
#' because the daily one excludes accumulated variables like precipitation.
#'
#' Grids are global extent, one file per (source, month) - not per country.
#' Per-country daily downloads would be tens of thousands of CDS jobs; this
#' way it's a few hundred for the whole 15-year backfill. `03_zonal_aggregate.R`
#' extracts each country's value afterwards, so a new country needs no new
#' download here, just a Stage 6 re-run.
#'
#' Runs incrementally via `months_to_process()`: full history on a first run,
#' new months only after that, plus a trailing `trailing_overwrite_months`
#' window re-downloaded every run (ERA5-Land revises its most recent months).
#'
#' Live-tested 2026-09-28 (one real month, all four sources): confirmed `day`
#' accepts a full month's list and the min/max statistic names are correct.
#' Also caught two bugs, both fixed in the helpers file: precipitation
#' downloads as a `.zip` regardless of requested format, and its value is a
#' mean daily rate in metres, not a monthly total (converted in Stage 7).
#'
#' Input : pages/country/country-config.csv (enabled-country count for the log
#'         line only - requests aren't shaped per country)
#' Output: Output/forecasting/covariates/climate/era5land/*.nc (cache, not
#'         git-tracked)
#'         Output/forecasting/covariates/climate/last_update.csv (checkpoint)
#'
#' Timeline:
#' ========
#' 28-09-2026: Created. Stage 4 of
#'   planning/2026_forecast_evaluation/04_Climate_Covariate_Pipeline_Plan.md.
#' 28-09-2026: Split pure functions out to utils/era5land_download_helpers.R.
#' 28-09-2026: Live-tested; fixed the precip zip-delivery and unit issues the
#'   test found (see helpers file).

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(lubridate)
  library(ecmwfr)
  library(cli)
})

# ---- Locate project root ---------------------------------------
if (!dir.exists("Output") && dir.exists("../../../../..")) setwd("../../../../..")
if (!dir.exists("Output")) {
  cli::cli_abort("Run from the DENV_global_observatory repo root (cannot find {.path Output/}).")
}

source("Scripts/forecasting/covariates/climate/utils/era5land_download_helpers.R")

# ---- Config (edit freely) ---------------------------------------
country_config_path <- "pages/country/country-config.csv"
out_dir <- "Output/forecasting/covariates/climate/era5land"
checkpoint_path <- "Output/forecasting/covariates/climate/last_update.csv"

# ---- Main -----------------------------------------------------------

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

n_enabled_countries <- readr::read_csv(country_config_path, show_col_types = FALSE) %>%
  dplyr::filter(enabled) %>%
  nrow()

checkpoint <- read_checkpoint(checkpoint_path)

date_end <- lubridate::floor_date(Sys.Date(), "month") - 1  # last complete month
date_start <- lubridate::floor_date(Sys.Date() - lubridate::years(default_backfill_years), "year")
all_months <- month_sequence(date_start, date_end)

# ---- log ----
cli::cli_h2("ERA5-Land download")
cli::cli_inform(c(
  "*" = "{length(all_months)} month(s) in range {format(date_start)} to {format(date_end)}",
  "*" = "{n_enabled_countries} enabled countries in {.path {country_config_path}} (grids are global-extent, not per-country)"
))

n_ok <- 0L
n_fail <- 0L

for (statistic in names(temp_statistics)) {
  months_needed <- months_to_process(all_months, checkpoint, statistic)

  # ---- log ----
  cli::cli_inform("{.field {statistic}}: {length(months_needed)} month(s) to download")

  for (ym in months_needed) {
    ym <- as.Date(ym, origin = "1970-01-01")
    target <- sprintf("temp_%s_%s.nc", statistic, format(ym, "%Y_%m"))
    ok <- download_one_month(build_temp_request(ym, statistic, target), out_dir)

    if (ok) {
      checkpoint <- record_checkpoint(checkpoint, statistic, ym)
      n_ok <- n_ok + 1L
    } else {
      n_fail <- n_fail + 1L
    }
  }
}

months_needed <- months_to_process(all_months, checkpoint, "precip")

# ---- log ----
cli::cli_inform("{.field precip}: {length(months_needed)} month(s) to download")

for (ym in months_needed) {
  ym <- as.Date(ym, origin = "1970-01-01")
  target <- sprintf("precip_%s.nc", format(ym, "%Y_%m"))
  ok <- download_one_month(build_precip_request(ym, target), out_dir)

  if (ok) {
    checkpoint <- record_checkpoint(checkpoint, "precip", ym)
    n_ok <- n_ok + 1L
  } else {
    n_fail <- n_fail + 1L
  }
}

readr::write_csv(checkpoint, checkpoint_path)

# ---- log ----
cli::cli_h2("ERA5-Land download complete")
cli::cli_inform(c(
  "*" = "{n_ok} file(s) downloaded or already present",
  "*" = if (n_fail > 0) "{.strong {n_fail}} file(s) failed - see warnings above" else "0 failures",
  "*" = "Checkpoint written: {.path {checkpoint_path}}"
))
