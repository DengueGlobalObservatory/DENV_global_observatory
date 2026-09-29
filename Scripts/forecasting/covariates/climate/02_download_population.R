#!/usr/bin/env Rscript

#' ---
#' title: "02_download_population"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Stage 5: downloads the population rasters needed to population-weight the
#' climate covariates: WorldPop R2025A constrained 1km counts, every third year
#' (2015/2018/2021/2024), each summed up to 0.1 degrees and cached (functions in
#' utils/population_download_helpers.R - see that file's header for why
#' WorldPop, and for the year strategy).
#'
#' Every calendar year in the requested range is mapped to the nearest
#' downloaded year (`resolve_wp_year()`); only the *distinct* mapped years are
#' downloaded. Each is a global raster, not per-country, same as the ERA5-Land
#' grids; `03_zonal_aggregate.R` extracts every country's value from whichever
#' year applies to a given climate-month. Values are persons per cell, so they
#' can be used as weights directly (no area conversion needed).
#'
#' No checkpoint file: an aggregated year already in `out_dir` is skipped.
#'
#' Input : pages/country/country-config.csv (enabled-country count for the log
#'         line only - requests aren't shaped per country)
#' Output: Output/forecasting/covariates/climate/population/worldpop_pop_<year>_0p1deg.tif
#'         (cache, not git-tracked)
#'
#' Timeline:
#' ========
#' 29-09-2026: Created. Stage 5 of
#'   planning/2026_forecast_evaluation/04_Climate_Covariate_Pipeline_Plan.md.
#' 29-09-2026: Rewritten for WorldPop (was GPWv4).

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
years_needed <- sort(unique(resolve_wp_year(calendar_years)))

# ---- log ----
cli::cli_h2("Population download")
cli::cli_inform(c(
  "*" = "{length(calendar_years)} calendar year(s) in range map to {length(years_needed)} WorldPop year(s): {.val {years_needed}}",
  "*" = "{n_enabled_countries} enabled countries in {.path {country_config_path}} (rasters are global-extent, not per-country)"
))

n_ok <- 0L
n_fail <- 0L

for (wp_year in years_needed) {
  result <- tryCatch(
    download_wp_population(wp_year, path = out_dir),
    error = function(e) e
  )

  # ---- check ----
  if (inherits(result, "error")) {
    cli::cli_warn(c(
      "Download failed for WorldPop {wp_year}:",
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
