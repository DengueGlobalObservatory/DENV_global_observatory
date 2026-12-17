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
#'         (read only for its iso3, origin_date, horizon and target_date keys)
#' Output: Output/forecasting/covariates/temporal/season_share_<snapshot_date>.csv
#'
#' Timeline:
#' ========
#' 15-12-2026: Created. Step 1: read the training panel and the forecast grid.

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
    iso3        = col_character(),
    origin_date = col_date(),  # month the forecast is made from
    horizon     = col_integer(),
    target_date = col_date()   # month being forecast
  )
)
