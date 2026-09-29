#!/usr/bin/env Rscript

#' ---
#' title: "02_download_population"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Stage 5: downloads the population raster(s) needed to population-weight the
#' climate covariates, via `geodata::population()` (functions in
#' utils/population_download_helpers.R). Source is GPWv4, not WorldPop -
#' see that file's header for why, and the plan's Context section for the
#' 2026-09-29 scope change and Katie's sign-off on the year-mapping tradeoff.
#'
#' GPWv4 only has five years (2000/2005/2010/2015/2020); every calendar year
#' in the requested range is mapped to the nearest of those
#' (`resolve_gpw_year()`), so only the *distinct* mapped years actually get
#' downloaded - for the pipeline's usual 15-year window this is typically
#' just 2010, 2015 and 2020. Each is a global raster, not per-country, same
#' as the ERA5-Land grids; `03_zonal_aggregate.R` extracts every country's
#' value from whichever year applies to a given climate-month.
#'
#' No checkpoint file (unlike 01_download_era5land.R): GPWv4's years are fixed
#' and never grow, and `geodata::population()` already skips a year already
#' cached in `out_dir`.
#'
#' Input : pages/country/country-config.csv (enabled-country count for the log
#'         line only - requests aren't shaped per country)
#' Output: Output/forecasting/covariates/climate/population/*.tif (cache, not
#'         git-tracked)
#'
#' Timeline:
#' ========
#' 29-09-2026: Created. Stage 5 of
#'   planning/2026_forecast_evaluation/04_Climate_Covariate_Pipeline_Plan.md.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(lubridate)
  library(cli)
})

# ---- Locate project root ---------------------------------------
if (!dir.exists("Output") && dir.exists("../../../../..")) setwd("../../../../..")
if (!dir.exists("Output")) {
  cli::cli_abort("Run from the DENV_global_observatory repo root (cannot find {.path Output/}).")
}

source("Scripts/forecasting/covariates/climate/utils/population_download_helpers.R")

# ---- Config (edit freely) ---------------------------------------
country_config_path <- "pages/country/country-config.csv"
out_dir <- "Output/forecasting/covariates/climate/population"
default_backfill_years <- 15L

# ---- Main -----------------------------------------------------------

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

n_enabled_countries <- readr::read_csv(country_config_path, show_col_types = FALSE) %>%
  dplyr::filter(enabled) %>%
  nrow()

date_end <- lubridate::floor_date(Sys.Date(), "month") - 1
date_start <- lubridate::floor_date(Sys.Date() - lubridate::years(default_backfill_years), "year")
calendar_years <- lubridate::year(date_start):lubridate::year(date_end)
years_needed <- sort(unique(resolve_gpw_year(calendar_years)))

# ---- log ----
cli::cli_h2("Population download")
cli::cli_inform(c(
  "*" = "{length(calendar_years)} calendar year(s) in range map to {length(years_needed)} GPWv4 year(s): {.val {years_needed}}",
  "*" = "{n_enabled_countries} enabled countries in {.path {country_config_path}} (rasters are global-extent, not per-country)"
))

n_ok <- 0L
n_fail <- 0L

for (gpw_year in years_needed) {
  result <- tryCatch(
    download_gpw_population(gpw_year, path = out_dir),
    error = function(e) e
  )

  # ---- check ----
  if (inherits(result, "error")) {
    cli::cli_warn(c(
      "Download failed for GPWv4 {gpw_year}:",
      "x" = conditionMessage(result)
    ))
    n_fail <- n_fail + 1L
  } else {
    n_ok <- n_ok + 1L
  }
}

# ---- log ----
cli::cli_h2("Population download complete")
cli::cli_inform(c(
  "*" = "{n_ok} year(s) downloaded or already present",
  "*" = if (n_fail > 0) "{.strong {n_fail}} year(s) failed - see warnings above" else "0 failures"
))
