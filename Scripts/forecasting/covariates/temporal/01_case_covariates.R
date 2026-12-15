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
#' Output: Output/forecasting/covariates/temporal/case_covariates_<snapshot_date>.csv
#'
#' Timeline:
#' ========
#' 14-12-2026: Created. Steps 1-5: settings and read the training panel; one
#'   row per country, forecast origin and lead; last recorded cases and their
#'   age; cases in the target month last year; mean and median total of recent
#'   complete seasons.
#' 15-12-2026: COVAR 2b: mean cases in the target month over the last 5 years;
#'   note that the nowcast prior month is not built yet; save the table.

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

# ----COVAR 2: Target month last year --------------------------------------------
# move each recorded month forward a year so it lines up with a target month
# the value comes from 12 months before the target month. Targets are at most 6
# months after the origin, so that month is 6 to 11 months before the origin
last_year <- recorded |>
  mutate(target_date = last_recorded_date %m+% months(12)) |>
  select(iso3, target_date, cases_target_month_last_year = cases_last_recorded)

# NA where the month a year earlier has no recorded value
case_covariates <- case_covariates |>
  left_join(
    last_year,
    by = join_by(iso3, target_date),
    relationship = "many-to-one"  # one value per country and target month
  )

# ----COVAR 2b: Mean cases in the target month, last 5 years -------------------
# move each recorded month forward 1 to 5 years, then average the months that
# land on the same target month. The newest is 12 months before the target, so
# all of them are before the origin
target_month_years <- crossing(
  recorded,
  years_ahead = seq_len(n_recent_years)
) |>
  mutate(target_date = last_recorded_date %m+% years(years_ahead)) |>
  group_by(iso3, target_date) |>
  summarise(
    target_month_years_used = n(),  # years with a recorded value
    cases_target_month_mean = mean(cases_last_recorded),
    .groups = "drop"
  ) |>
  mutate(
    cases_target_month_mean = if_else(
      target_month_years_used >= min_recent_years, cases_target_month_mean, NA
    )
  )

case_covariates <- case_covariates |>
  left_join(
    target_month_years,
    by = join_by(iso3, target_date),
    relationship = "many-to-one"  # one summary per country and target month
  ) |>
  mutate(target_month_years_used = replace_na(target_month_years_used, 0L))

# ----COVAR 3: Season total over recent complete seasons -----------------------
# one total per country and season, from recorded months only. A season runs 12
# months from the country's low month and is named by the year it starts in
season_totals <- panel |>
  filter(data_status %in% c("observed", "corrected")) |>
  mutate(season_start_year = if_else(
    month(date) >= mean_low_month, year(date), year(date) - 1
  )) |>
  group_by(iso3, season_start_year) |>
  summarise(
    season_total = sum(cases),
    n_months     = n(),
    season_end   = max(date),
    .groups      = "drop"
  ) |>
  filter(n_months == 12)  # a season with any gap is left out

# for each origin, the most recent seasons that had already ended
season_summary <- case_covariates |>
  distinct(iso3, origin_date) |>
  mutate(oldest_allowed = origin_date %m-% years(max_season_age_years)) |>
  left_join(
    season_totals,
    by = join_by(iso3, origin_date >= season_end, oldest_allowed < season_end)
  ) |>
  group_by(iso3, origin_date) |>
  slice_max(season_end, n = n_recent_seasons) |>
  summarise(
    seasons_used        = sum(!is.na(season_total)),  # 0 if none matched
    season_total_mean   = mean(season_total),
    season_total_median = median(season_total),
    .groups             = "drop"
  ) |>
  mutate(
    season_total_mean = if_else(
      seasons_used >= min_recent_seasons, season_total_mean, NA
    ),
    season_total_median = if_else(
      seasons_used >= min_recent_seasons, season_total_median, NA
    )
  )

case_covariates <- case_covariates |>
  left_join(
    season_summary,
    by = join_by(iso3, origin_date),
    relationship = "many-to-one"  # one summary per country and origin
  )

# ----NOTE: Nowcast prior month, not built yet ---------------------------------
# Each row has the last recorded value and its age (months_since_recorded) but
# no nowcast value for the months after it. Current idea is that model should
# be built with recorded data but tested on nowcast -- need feedback

# ---- Save the table ---------------------------------------------------------
# one file per snapshot; write_csv() does not create the folder, so make it
# first (no warning if it already exists)
out_dir <- file.path(forecast_out, "covariates", "temporal")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

write_csv(
  case_covariates,
  file.path(out_dir, paste0("case_covariates_", snapshot_date, ".csv"))
)
