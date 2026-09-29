#!/usr/bin/env Rscript

#' ---
#' title: "03_zonal_aggregate"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Stage 6: reduces the global ERA5-Land grids from Stage 4 to one value per
#' enabled country, both population-weighted (WorldPop, Stage 5) and
#' unweighted (`_unwt`, polygon-area mean). Functions live in
#' utils/zonal_aggregate_helpers.R (polygon choice, why population is
#' resampled onto the ERA5 grid, and the two fallbacks are documented there).
#'
#' Two outputs because the sources have different grain:
#'   - daily temperature (mean/min/max, Kelvin - conversion is Stage 7)
#'   - monthly precipitation (mean daily rate in metres - conversion is Stage 7)
#'
#' Population year for each climate month is the nearest downloaded WorldPop
#' year (`resolve_wp_year()`), already summed to 0.1 degrees.
#'
#' Incremental: a month is (re-)extracted if it is in the trailing overwrite
#' window (ERA5-Land revises recent months), or if any enabled country has no
#' row for it - so a country added to `country-config.csv` is picked up here
#' against grids already on disk, with no new download.
#'
#' Input : Output/forecasting/covariates/climate/era5land/*.nc (Stage 4)
#'         Output/forecasting/covariates/climate/population/*.tif (Stage 5)
#'         pages/country/country-config.csv
#' Output: Output/forecasting/covariates/climate/country_daily_temperature.csv
#'         Output/forecasting/covariates/climate/country_monthly_precip.csv
#'
#' Timeline:
#' ========
#' 29-09-2026: Created. Stage 6 of
#'   planning/2026_forecast_evaluation/04_Climate_Covariate_Pipeline_Plan.md.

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
era5_dir <- file.path(climate_dir, "era5land")
pop_dir <- file.path(climate_dir, "population")
temp_out_path <- file.path(climate_dir, "country_daily_temperature.csv")
precip_out_path <- file.path(climate_dir, "country_monthly_precip.csv")

# ---- Setup ------------------------------------------------------------

polys <- load_country_polygons(country_config_path)
enabled_iso3 <- polys$iso3

era5_files <- list.files(era5_dir, pattern = "\\.nc$", full.names = TRUE)
if (length(era5_files) == 0) {
  cli::cli_abort("No ERA5-Land files in {.path {era5_dir}} - run 01_download_era5land.R first.")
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

read_existing <- function(path, date_col) {
  if (file.exists(path)) {
    readr::read_csv(path, show_col_types = FALSE, col_types = readr::cols(iso3 = "c"))
  } else {
    NULL
  }
}

existing_temp <- read_existing(temp_out_path)
existing_precip <- read_existing(precip_out_path)

done_temp <- if (is.null(existing_temp)) {
  tibble::tibble(year_month = as.Date(character()), iso3 = character())
} else {
  existing_temp %>% dplyr::transmute(year_month = floor_date(date, "month"), iso3) %>% dplyr::distinct()
}
done_precip <- if (is.null(existing_precip)) {
  tibble::tibble(year_month = as.Date(character()), iso3 = character())
} else {
  existing_precip %>% dplyr::distinct(year_month, iso3)
}

temp_todo <- months_to_extract(temp_months, done_temp, enabled_iso3, trailing_overwrite_months)
precip_todo <- months_to_extract(precip_months, done_precip, enabled_iso3, trailing_overwrite_months)

# ---- log ----
cli::cli_h2("Zonal aggregation")
cli::cli_inform(c(
  "*" = "{length(enabled_iso3)} enabled countries",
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

# ---- Temperature ------------------------------------------------------

extract_temperature_month <- function(ym) {
  weights <- get_weights(ym)

  purrr::map(names(temp_statistics), function(stat) {
    file <- file_index$file[file_index$source == paste0("temp_", stat) & file_index$year_month == ym]
    r <- read_era5_raster(file)
    dates <- layer_dates(ym, terra::nlyr(r))

    extract_country_values(r, polys, weights) %>%
      dplyr::mutate(date = dates[layer], variable = temp_statistics[[stat]]) %>%
      dplyr::select(iso3, date, variable, value, value_unwt, wt_fallback, filled)
  }) %>%
    dplyr::bind_rows() %>%
    dplyr::group_by(iso3, date) %>%
    dplyr::summarise(
      temp_mean = value[variable == "temp_mean"],
      temp_min = value[variable == "temp_min"],
      temp_max = value[variable == "temp_max"],
      temp_mean_unwt = value_unwt[variable == "temp_mean"],
      temp_min_unwt = value_unwt[variable == "temp_min"],
      temp_max_unwt = value_unwt[variable == "temp_max"],
      wt_fallback = any(wt_fallback),
      filled = any(filled),
      .groups = "drop"
    )
}

new_temp <- purrr::map(temp_todo, function(ym) {
  ym <- as.Date(ym, origin = "1970-01-01")
  cli::cli_inform("temperature {format(ym, '%Y-%m')}")
  extract_temperature_month(ym)
}) %>%
  dplyr::bind_rows()

# ---- Precipitation ----------------------------------------------------

new_precip <- purrr::map(precip_todo, function(ym) {
  ym <- as.Date(ym, origin = "1970-01-01")
  cli::cli_inform("precipitation {format(ym, '%Y-%m')}")
  r <- read_era5_raster(file_index$file[file_index$source == "precip" & file_index$year_month == ym])

  extract_country_values(r, polys, get_weights(ym)) %>%
    dplyr::transmute(
      iso3, year_month = ym,
      precip_rate_m = value, precip_rate_m_unwt = value_unwt,
      wt_fallback, filled
    )
}) %>%
  dplyr::bind_rows()

# ---- Combine and write ------------------------------------------------

replace_rows <- function(existing, new, key_cols) {
  if (is.null(existing)) return(new)
  if (nrow(new) == 0) return(existing)
  dplyr::anti_join(existing, new, by = key_cols) %>% dplyr::bind_rows(new)
}

temp_out <- replace_rows(existing_temp, new_temp, c("iso3", "date")) %>% dplyr::arrange(iso3, date)
precip_out <- replace_rows(existing_precip, new_precip, c("iso3", "year_month")) %>% dplyr::arrange(iso3, year_month)

# ---- check ----
n_na_temp <- sum(is.na(temp_out$temp_mean) | is.na(temp_out$temp_min) | is.na(temp_out$temp_max))
n_na_precip <- sum(is.na(precip_out$precip_rate_m))
if (n_na_temp > 0 || n_na_precip > 0) {
  cli::cli_warn(c(
    "Missing country values remain after fallbacks:",
    "x" = "{n_na_temp} temperature row(s), {n_na_precip} precipitation row(s) - countries: {.val {unique(c(temp_out$iso3[is.na(temp_out$temp_mean)], precip_out$iso3[is.na(precip_out$precip_rate_m)]))}}"
  ))
}
if (any(temp_out$temp_max < temp_out$temp_min, na.rm = TRUE)) {
  cli::cli_warn("Some rows have temp_max < temp_min - check the downloaded grids.")
}

readr::write_csv(temp_out, temp_out_path)
readr::write_csv(precip_out, precip_out_path)

# ---- log ----
cli::cli_h2("Zonal aggregation complete")
cli::cli_inform(c(
  "*" = "temperature: {nrow(temp_out)} country-day rows ({nrow(new_temp)} new/updated), {sum(temp_out$wt_fallback)} weight fallback(s), {sum(temp_out$filled)} gap-filled",
  "*" = "precipitation: {nrow(precip_out)} country-month rows ({nrow(new_precip)} new/updated), {sum(precip_out$wt_fallback)} weight fallback(s), {sum(precip_out$filled)} gap-filled",
  "*" = "written: {.path {temp_out_path}}, {.path {precip_out_path}}"
))
