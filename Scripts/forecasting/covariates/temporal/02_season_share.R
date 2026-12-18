#!/usr/bin/env Rscript

#' ---
#' title: "02_season_share"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Builds the secondary temporal covariates for the forecast models: the shape
#' of the recent seasons (the target month's share of the season, and how much
#' the season totals and shares vary) and a recent severity ratio. Each
#' covariate uses only seasons and months that had ended at the forecast origin.
#' Run from the DENV_global_observatory repo root, after 01_case_covariates.R.
#'
#' Input : Output/forecasting/training_data/training_panel_<snapshot_date>.csv
#'         Output/forecasting/covariates/temporal/case_covariates_<snapshot_date>.csv
#'         (read only for its iso3, origin_date, horizon and target_date keys,
#'         and last_recorded_date)
#' Output: Output/forecasting/covariates/temporal/season_share_<snapshot_date>.csv
#'
#' Timeline:
#' ========
#' 15-12-2026: Created. Step 1: read the training panel and the forecast grid.
#' 17-12-2026: COVAR 1: each month's share of its complete season; mean share
#'   of the target month over recent complete seasons. COVAR 2: variability of
#'   recent season totals.
#' 18-12-2026: COVAR 2b: variability (SD) of the target month's share. COVAR 3:
#'   recent severity ratio (latest 3 recorded months, observed / expected).
#'   Saved the table.

# ---- Setup ------------------------------------------------------------------
library(dplyr)
library(tidyr)
library(readr)
library(lubridate)

# snapshot_date, forecast_out and the recent-season settings are in the config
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
    mean_low_month = col_double()     # season start month
  )
)

# ---- Read the forecast grid -------------------------------------------------
# the same iso3 x origin_date x horizon rows as the basic covariates, so the
# two files join on these four keys
grid_path <- file.path(
  forecast_out, "covariates", "temporal",
  paste0("case_covariates_", snapshot_date, ".csv")
)

season_covariates <- read_csv(
  grid_path,
  col_types = cols_only(
    iso3               = col_character(),
    origin_date        = col_date(),  # month the forecast is made from
    horizon            = col_integer(),
    target_date        = col_date(),  # month being forecast
    last_recorded_date = col_date()   # latest recorded month at the origin
  )
)

# ----COVAR 1: Monthly share of the season -------------------------------------
# one row per country and month, for complete seasons only. A season runs 12
# months from the country's low month and is named by the year it starts in
season_months <- panel |>
  filter(data_status %in% c("observed", "corrected")) |>
  mutate(season_start_year = if_else(
    month(date) >= mean_low_month, year(date), year(date) - 1
  )) |>
  group_by(iso3, season_start_year) |>
  filter(n() == 12) |>  # a season with any gap is left out
  mutate(
    calendar_month = month(date),
    season_end     = max(date),
    season_total   = sum(cases),
    # this month's share of the season; blank if the season had no cases
    month_share    = if_else(season_total > 0, cases / season_total, NA)
  ) |>
  ungroup()

# ----COVAR 1b: Mean share of the target month, recent seasons -----------------
# one row per country and complete season
seasons <- season_months |>
  distinct(iso3, season_start_year, season_end, season_total)

# for each origin, the most recent seasons that had already ended
recent_seasons <- season_covariates |>
  distinct(iso3, origin_date) |>
  mutate(oldest_allowed = origin_date %m-% years(max_season_age_years)) |>
  inner_join(
    seasons,
    by = join_by(iso3, origin_date >= season_end, oldest_allowed < season_end)
  ) |>
  group_by(iso3, origin_date) |>
  slice_max(season_end, n = n_recent_seasons) |>
  ungroup()

# average each calendar month's share over those seasons
target_shares <- recent_seasons |>
  inner_join(
    select(season_months, iso3, season_start_year, calendar_month, month_share),
    by = join_by(iso3, season_start_year),
    relationship = "many-to-many"  # 12 months a season, many origins a season
  ) |>
  group_by(iso3, origin_date, calendar_month) |>
  summarise(
    share_seasons_used      = sum(!is.na(month_share)),
    target_month_share_mean = mean(month_share, na.rm = TRUE),
    .groups                 = "drop"
  ) |>
  mutate(
    target_month_share_mean = if_else(
      share_seasons_used >= min_recent_seasons, target_month_share_mean, NA
    )
  )

# attach the share for the calendar month being forecast
season_covariates <- season_covariates |>
  mutate(calendar_month = month(target_date)) |>
  left_join(
    target_shares,
    by = join_by(iso3, origin_date, calendar_month),
    relationship = "many-to-one"  # one share per country, origin and month
  ) |>
  mutate(share_seasons_used = replace_na(share_seasons_used, 0L)) |>
  select(-calendar_month)

# ----COVAR 2: Variability of recent season totals -----------------------------
# coefficient of variation (standard deviation / mean) of the totals of the same
# recent seasons; higher means seasons have differed more in size
season_variability <- recent_seasons |>
  group_by(iso3, origin_date) |>
  summarise(
    season_total_cv = if_else(
      n() >= min_seasons_variability,
      sd(season_total) / mean(season_total),
      NA
    ),
    .groups = "drop"
  )

season_covariates <- season_covariates |>
  left_join(
    season_variability,
    by = join_by(iso3, origin_date),
    relationship = "many-to-one"  # one value per country and origin
  )

# ----COVAR 2b: Variability of the target month's share ------------------------
# standard deviation of the target month's share across the same recent seasons;
# higher means the shape of the season has been less stable. Raw share, not a CV,
# because a share close to zero would make a CV very large
share_variability <- recent_seasons |>
  inner_join(
    select(season_months, iso3, season_start_year, calendar_month, month_share),
    by = join_by(iso3, season_start_year),
    relationship = "many-to-many"  # 12 months a season, many origins a season
  ) |>
  group_by(iso3, origin_date, calendar_month) |>
  summarise(
    target_month_share_sd = if_else(
      sum(!is.na(month_share)) >= min_seasons_variability,
      sd(month_share, na.rm = TRUE),
      NA
    ),
    .groups = "drop"
  )

season_covariates <- season_covariates |>
  mutate(calendar_month = month(target_date)) |>
  left_join(
    share_variability,
    by = join_by(iso3, origin_date, calendar_month),
    relationship = "many-to-one"  # one value per country, origin and month
  ) |>
  select(-calendar_month)

# ----COVAR 3: Recent severity ratio -------------------------------------------
# observed cases over expected cases in the latest recorded months (the same
# ratio as the GDO shows), where expected is the mean for that 
# month over the recent complete seasons

# A: the latest recorded month at each origin and the months before it
recent_months <- season_covariates |>
  distinct(iso3, origin_date, last_recorded_date) |>
  filter(!is.na(last_recorded_date)) |>  # nothing recorded yet at this origin
  cross_join(tibble(months_back = 0:(n_severity_months - 1))) |>
  mutate(
    month_date     = last_recorded_date %m-% months(months_back),
    calendar_month = month(month_date)
  )

# observed cases; blank if the month was not recorded
observed_cases <- panel |>
  filter(data_status %in% c("observed", "corrected")) |>
  select(iso3, month_date = date, observed = cases)

# B: expected cases, the mean of each calendar month over the recent seasons
expected_cases <- recent_seasons |>
  inner_join(
    select(season_months, iso3, season_start_year, calendar_month, cases),
    by = join_by(iso3, season_start_year),
    relationship = "many-to-many"  # 12 months a season, many origins a season
  ) |>
  group_by(iso3, origin_date, calendar_month) |>
  summarise(
    expected_seasons = n(),
    expected         = mean(cases),
    .groups          = "drop"
  )

# C: ratio of the sums over the latest months; blank unless every month was
# recorded, had enough seasons and had some expected cases
recent_severity <- recent_months |>
  left_join(
    observed_cases,
    by = join_by(iso3, month_date),
    relationship = "many-to-one"
  ) |>
  left_join(
    expected_cases,
    by = join_by(iso3, origin_date, calendar_month),
    relationship = "many-to-one"
  ) |>
  group_by(iso3, origin_date) |>
  summarise(
    months_ready = sum(
      !is.na(observed) & !is.na(expected) & expected_seasons >= min_recent_seasons
    ),
    severity_ratio_recent = if_else(
      months_ready == n_severity_months & sum(expected) > 0,
      sum(observed) / sum(expected),
      NA
    ),
    .groups = "drop"
  ) |>
  select(iso3, origin_date, severity_ratio_recent)

season_covariates <- season_covariates |>
  left_join(
    recent_severity,
    by = join_by(iso3, origin_date),
    relationship = "many-to-one"  # one value per country and origin
  ) |>
  select(-last_recorded_date)

# ---- Save the table ---------------------------------------------------------
# one file per snapshot, next to the basic covariates; the two files join on
# iso3, origin_date, horizon and target_date
out_dir <- file.path(forecast_out, "covariates", "temporal")

write_csv(
  season_covariates,
  file.path(out_dir, paste0("season_share_", snapshot_date, ".csv"))
)
