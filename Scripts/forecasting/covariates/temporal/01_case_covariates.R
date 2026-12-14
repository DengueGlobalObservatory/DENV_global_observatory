#!/usr/bin/env Rscript

#' ---
#' title: "01_case_covariates"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Builds the basic temporal (case-based) covariates for the forecast models.
#' Each covariate uses only what had been observed at the forecast origin.
#' Run from the DENV_global_observatory repo root.
#'
#' Input : Output/forecasting/training_data/training_panel_<snapshot_date>.csv
#' Output: Output/forecasting/covariates/temporal/  (written in a later step)
#'
#' Timeline:
#' ========
#' 14-12-2026: Created. Step 1: settings and read the training panel.
#' 14-12-2026: Step 2: one row per country, forecast origin and lead.
#' 14-12-2026: Step 3: last recorded cases at each origin and their age.
#' 14-12-2026: Step 4: cases in the same month last year.

# ---- Setup ------------------------------------------------------------------
library(dplyr)
library(tidyr)
library(readr)
library(lubridate)

# snapshot_date, forecast_out and forecast_horizons are set in the config
source("Scripts/forecasting/00_config.R")

# ---- Read the training panel ------------------------------------------------
# one row per country-month, made by 01_prepare_training_data.R
panel_path <- file.path(
  forecast_out, "training_data",
  paste0("training_panel_", snapshot_date, ".csv")
)

# cols_only() reads just the columns listed and fixes the type of each one
panel <- read_csv(
  panel_path,
  col_types = cols_only(
    iso3           = col_character(),
    date           = col_date(),      # first day of the month
    cases          = col_double(),    # NA on gap months
    data_status    = col_character(), # observed, corrected, estimated, gap
    mean_low_month = col_double()     # season start month, for season totals
  )
)

# ---- One row per country, forecast origin and lead --------------------------
# first month each country appears in the panel
first_months <- panel |>
  group_by(iso3) |>
  summarise(first_month = min(date))
# range for 2010-2022

# define hindcast pairs:
# origin = the month the forecast is made from;
# horizon = months ahead of it
case_covariates <- crossing(
  iso3        = panel$iso3,  # crossing() drops the repeated codes
  origin_date = seq(min(panel$date), max(panel$date), by = "month"),
  horizon     = forecast_horizons
) |>
  left_join(first_months, by = "iso3") |>
  filter(origin_date >= first_month) |>  # no data exists before this
  mutate(target_date = origin_date %m+% months(horizon)) |>  # month forecast
  select(iso3, origin_date, horizon, target_date)

# ----COVAR 1: Last recorded cases at each origin -------------------------------------
# recorded months only: leaves out nowcast ("estimated") and gap months
recorded <- panel |>
  filter(data_status %in% c("observed", "corrected")) |>
  select(iso3, last_recorded_date = date, cases_last_recorded = cases)

# closest() picks the latest recorded month at or before each origin
case_covariates <- case_covariates |>
  left_join(
    recorded,
    by = join_by(iso3, closest(origin_date >= last_recorded_date)),
    relationship = "many-to-one"  # errors if an origin matches two rows
  ) |>
  # age of that value at the origin, 0 = recorded in the origin month itself
  mutate(months_since_recorded = time_length(
    interval(last_recorded_date, origin_date), unit = "month"
  ))

# ----COVAR 2: Same month last year --------------------------------------------
# move each recorded month forward a year so it lines up with a target month
# the value comes from 12 months before the target month. Targets are at most 6
# months after the origin, so that month is 6 to 11 months before the origin
last_year <- recorded |>
  mutate(target_date = last_recorded_date %m+% months(12)) |>
  select(iso3, target_date, cases_same_month_last_year = cases_last_recorded)

# NA where the month a year earlier has no recorded value
case_covariates <- case_covariates |>
  left_join(
    last_year,
    by = join_by(iso3, target_date),
    relationship = "many-to-one"  # one value per country and target month
  )
