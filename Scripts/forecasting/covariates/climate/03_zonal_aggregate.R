#!/usr/bin/env Rscript

#' ---
#' title: "03_zonal_aggregate"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Stage 6 (archive mode): reduces ERA5-Land grids already sitting in the raw
#' cache to one value per country, population-weighted and unweighted
#' (`_unwt`). Use this to (re-)extract from grids on disk; the streaming driver
#' 01b_stream_era5land.R does the same per month straight after each download.
#' Both call the same functions (utils/zonal_aggregate_helpers.R - polygon
#' choice, population alignment and the fallbacks are documented there).
#'
#' Output is one small CSV per month and kind under `tables_dir`:
#'   temperature/temperature_YYYY_MM.csv  (daily, Kelvin)
#'   precip/precip_YYYY_MM.csv            (monthly, mean daily rate in metres)
#' Unit conversion and derived variables are Stage 7.
#'
#' A month is (re-)extracted if it is in the trailing overwrite window, or any
#' extracted country has no row for it.
#'
#' Input : raw ERA5-Land `.nc` files in `era5_dir`; population rasters (Stage 5)
#' Output: Output/forecasting/covariates/climate/country_tables/
#'
#' Timeline:
#' ========
#' 29-09-2026: Created. Stage 6 of
#'   planning/2026_forecast_evaluation/04_Climate_Covariate_Pipeline_Plan.md.
#' 29-09-2026: Switched to per-month output tables; month logic moved into the
#'   helpers so the streaming driver shares it.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(magrittr)
  library(cli)
})

# ---- Locate project root ---------------------------------------
if (!dir.exists("Output") && dir.exists("../../../../..")) setwd("../../../../..")
if (!dir.exists("Output")) {
  cli::cli_abort("Run from the DENV_global_observatory repo root (cannot find {.path Output/}).")
}

source("Scripts/forecasting/covariates/climate/utils/era5land_download_helpers.R")
source("Scripts/forecasting/covariates/climate/utils/population_download_helpers.R")
source("Scripts/forecasting/covariates/climate/utils/zonal_aggregate_helpers.R")

# ---- Config (edit freely) ---------------------------------------
country_config_path <- "pages/country/country-config.csv"
climate_dir <- "Output/forecasting/covariates/climate"
era5_dir <- Sys.getenv("GDO_ERA5_DIR", file.path(climate_dir, "era5land"))
pop_dir <- file.path(climate_dir, "population")
tables_dir <- file.path(climate_dir, "country_tables")
extract_all_countries <- TRUE  # see load_country_polygons()

# ---- Setup ------------------------------------------------------------

polys <- load_country_polygons(country_config_path, all_countries = extract_all_countries)
iso3_all <- polys$iso3

era5_files <- list.files(era5_dir, pattern = "\\.nc$", full.names = TRUE)
if (length(era5_files) == 0) {
  cli::cli_abort("No ERA5-Land files in {.path {era5_dir}} - run 01_download_era5land.R or 01b_stream_era5land.R first.")
}

file_index <- tibble::tibble(file = era5_files) %>%
  dplyr::mutate(parsed = lapply(file, parse_era5_filename)) %>%
  dplyr::mutate(
    source = vapply(parsed, function(p) p$source, character(1)),
    year_month = as.Date(vapply(parsed, function(p) as.numeric(p$year_month), numeric(1)), origin = "1970-01-01")
  ) %>%
  dplyr::select(-parsed)

# Months with all three temperature statistics on disk / with precipitation.
temp_sources <- paste0("temp_", names(temp_statistics))
temp_months <- file_index %>%
  dplyr::filter(source %in% temp_sources) %>%
  dplyr::count(year_month) %>%
  dplyr::filter(n == length(temp_sources)) %>%
  dplyr::pull(year_month)
precip_months <- file_index$year_month[file_index$source == "precip"]

temp_todo <- months_to_extract(temp_months, read_done_months(tables_dir, "temperature"), iso3_all, trailing_overwrite_months)
precip_todo <- months_to_extract(precip_months, read_done_months(tables_dir, "precip"), iso3_all, trailing_overwrite_months)

# ---- log ----
cli::cli_h2("Zonal aggregation")
cli::cli_inform(c(
  "*" = "{length(iso3_all)} countries extracted",
  "*" = "temperature: {length(temp_todo)} of {length(temp_months)} month(s) to extract",
  "*" = "precipitation: {length(precip_todo)} of {length(precip_months)} month(s) to extract"
))

# Population aligned to the ERA5 grid, computed once per WorldPop year on use.
template <- read_era5_raster(file_index$file[1])
pop_weights <- list()
get_weights <- function(year_month) {
  key <- as.character(resolve_wp_year(lubridate::year(year_month)))
  if (is.null(pop_weights[[key]])) {
    pop_weights[[key]] <<- align_population(download_wp_population(as.numeric(key), pop_dir), template)
  }
  pop_weights[[key]]
}

# ---- Extract ----------------------------------------------------------

for (ym in sort(unique(c(temp_todo, precip_todo)))) {
  ym <- as.Date(ym, origin = "1970-01-01")
  kinds <- c(if (ym %in% temp_todo) "temperature", if (ym %in% precip_todo) "precip")
  cli::cli_inform("{format(ym, '%Y-%m')}: {kinds}")
  process_month(ym, era5_dir, polys, get_weights(ym), tables_dir, kinds)
}

# ---- check / log ----
cli::cli_h2("Zonal aggregation complete")
cli::cli_inform("Country tables in {.path {tables_dir}}")
