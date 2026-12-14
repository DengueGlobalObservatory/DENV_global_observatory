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

# ---- Setup ------------------------------------------------------------------
library(readr)

# snapshot_date and forecast_out are set in the config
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
