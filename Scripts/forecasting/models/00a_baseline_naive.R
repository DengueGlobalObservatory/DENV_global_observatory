#' ---
#' title: "00a_baseline_naive"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Baseline 1 for the forecast evaluation: a naive model. DEFINITION ONLY - this
#' file builds the object `naive_model` and does nothing else (no file I/O, no
#' config, no fitting on source). A stage runner sources it and calls the pieces
#' through the shared contract in models/utils/forecast_helpers.R.
#'
#' Every function in this file is prefixed `naive_` and is private to it.
#'
#' Methods (spec$method):
#'   "persistence"    - every horizon forecast as the last valued month
#'   "seasonal_naive" - target month m forecast as the value 12 months before m
#'
#' Intervals: the point forecast plus *median-centred* empirical quantiles of
#'   that country's own historical naive errors within the training window - so
#'   `.pred` stays the naive point forecast and the interval carries the error
#'   spread, not the error bias. Countries with fewer than spec$min_error_n
#'   errors fall back to a pooled (all-country) error distribution.
#'
#' Timeline:
#' ========
#' 03-09-2026: Created.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(lubridate)
})

if (!exists("new_forecast_model")) {
  source("Scripts/forecasting/models/utils/forecast_helpers.R")
}

# Interval quantile probabilities. Names are the output column suffixes; these
# are the 50% and 90% central predictive intervals.
naive_interval_probs <- c(lower90 = 0.05, lower50 = 0.25, upper50 = 0.75, upper90 = 0.95)

naive_spec <- list(
  method         = "persistence",
  # Ceiling for pre-computing error statistics, NOT the forecast horizon set.
  # predict() serves whatever horizons the runner puts in `targets` (built from
  # config's forecast_horizons); only horizons beyond this need it bumped.
  max_horizon    = 12L,
  min_error_n    = 10L,
  interval_probs = naive_interval_probs
)

# ---- internal helpers --------------------------------------------

#' Historical naive-forecast errors: one row per usable (iso3, h, error).
#'
#' For each month t in a country's training history, how far off the naive rule
#' would have been if used at t to predict month t + h. These errors set the
#' interval width in naive_error_quantiles().
#'
#' @param train_df Long training panel (needs iso3, date, cases).
#' @param method "persistence" or "seasonal_naive".
#' @param max_horizon Compute errors for h = 1..max_horizon.
naive_error_table <- function(train_df, method, max_horizon) {
  # One row per country-month, time-ordered so lead()/lag() step through months.
  # Gap months stay in (cases = NA); a shift that lands on/from a gap gives NA
  # and is dropped below - so an error never spans a reporting gap.
  base <- train_df %>%
    dplyr::arrange(iso3, date) %>%
    dplyr::select(iso3, date, cases)

  if (method == "persistence") {
    # Persistence uses cases[t] as the forecast for month t + h, so
    #   error = actual - forecast = cases[t + h] - cases[t].
    # Compute that for every horizon and stack the horizons together.
    purrr::map_dfr(seq_len(max_horizon), function(h) {
      base %>%
        dplyr::group_by(iso3) %>%
        # lead(cases, h): the case count h rows (= h months) later.
        dplyr::mutate(err = dplyr::lead(cases, h) - cases) %>%
        dplyr::ungroup() %>%
        dplyr::filter(!is.na(err)) %>%  # both endpoints must be observed
        dplyr::transmute(iso3, h = as.integer(h), err)
    })
  } else {
    # Seasonal-naive uses cases[t - 12] as the forecast for month t, so
    #   error = cases[t] - cases[t - 12].
    # This does not depend on the forecast horizon - compute it once...
    one <- base %>%
      dplyr::group_by(iso3) %>%
      dplyr::mutate(err = cases - dplyr::lag(cases, 12L)) %>%
      dplyr::ungroup() %>%
      dplyr::filter(!is.na(err)) %>%
      dplyr::select(iso3, err)
    # ...then attach the same pool to every horizon so the shape matches the
    # persistence branch (columns iso3, err, h).
    tidyr::crossing(one, h = seq_len(max_horizon))
  }
}

#' Median-centred empirical error quantiles.
#'
#' Per group, returns quantile(err, p) - median(err) for the four interval
#' probabilities. Because the median is subtracted, adding these to a point
#' forecast widens an interval *around* it (50% band between lower50/upper50,
#' 90% between lower90/upper90) without moving the point.
#'
#' @param err_tbl Output of naive_error_table().
#' @param probs Named vector (lower90/lower50/upper50/upper90) of probabilities.
#' @param by Grouping: c("iso3", "h") for a per-country interval, "h" to pool
#'   every country (the small-sample fallback).
naive_error_quantiles <- function(err_tbl, probs, by = c("iso3", "h")) {
  err_tbl %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) %>%
    dplyr::summarise(
      n_err   = dplyr::n(),  # errors behind this quantile set
      .q50    = stats::quantile(err, 0.5, names = FALSE, type = 7),
      lower90 = stats::quantile(err, probs[["lower90"]], names = FALSE, type = 7) - .q50,
      lower50 = stats::quantile(err, probs[["lower50"]], names = FALSE, type = 7) - .q50,
      upper50 = stats::quantile(err, probs[["upper50"]], names = FALSE, type = 7) - .q50,
      upper90 = stats::quantile(err, probs[["upper90"]], names = FALSE, type = 7) - .q50,
      .groups = "drop"
    ) %>%
    dplyr::select(-.q50)
}

# ---- fit --------------------------------------------------------
naive_fit <- function(train_df, spec = naive_spec) {
  if (!all(c("iso3", "date", "cases") %in% names(train_df))) {
    cli::cli_abort("`train_df` needs columns {.field iso3}, {.field date}, {.field cases}.")
  }
  spec$method <- match.arg(spec$method, c("persistence", "seasonal_naive"))

  # Observed (non-gap) months only, time-ordered.
  valued <- train_df %>%
    dplyr::filter(!is.na(cases)) %>%
    dplyr::select(iso3, date, cases) %>%
    dplyr::arrange(iso3, date)

  # Each country's most recent observed month (the persistence anchor).
  last_value <- valued %>%
    dplyr::group_by(iso3) %>%
    dplyr::summarise(
      last_date  = dplyr::last(date),
      last_cases = dplyr::last(cases),
      n_valued   = dplyr::n(),
      .groups    = "drop"
    )

  # Interval offsets: per-country where there are enough errors, else pooled.
  err_tbl <- naive_error_table(train_df, spec$method, spec$max_horizon)
  error_q <- naive_error_quantiles(err_tbl, spec$interval_probs, by = c("iso3", "h")) %>%
    dplyr::filter(n_err >= spec$min_error_n)
  pooled_q <- naive_error_quantiles(err_tbl, spec$interval_probs, by = "h")

  structure(
    list(
      name       = "naive",
      spec       = spec,
      trained_to = if (nrow(valued) > 0) max(valued$date) else as.Date(NA),
      last_value = last_value,
      valued     = valued,    # kept for the seasonal_naive date lookup
      error_q    = error_q,
      pooled_q   = pooled_q
    ),
    class = "naive_model_fit"
  )
}

# ---- predict --------------------------------------------------
naive_predict <- function(fitted, targets, spec = fitted$spec) {
  need <- c("iso3", "origin_date", "horizon", "target_date")
  if (!all(need %in% names(targets))) {
    cli::cli_abort("`targets` needs columns {.field {need}}.")
  }
  if (max(targets$horizon) > spec$max_horizon) {
    cli::cli_abort(c(
      "`targets` asks for horizon {max(targets$horizon)} but the fit only covers {spec$max_horizon}.",
      "i" = "Raise {.code spec$max_horizon} and refit."
    ))
  }

  # Point forecast per target row.
  point <- switch(
    spec$method,
    persistence = targets %>%
      dplyr::left_join(
        dplyr::select(fitted$last_value, iso3, .pred = last_cases),
        by = "iso3"
      ),
    seasonal_naive = targets %>%
      # forecast for target_date = the observed value 12 months earlier
      dplyr::mutate(ref_date = target_date %m-% months(12L)) %>%
      dplyr::left_join(
        dplyr::transmute(fitted$valued, iso3, ref_date = date, .pred = cases),
        by = c("iso3", "ref_date")
      ) %>%
      dplyr::select(-ref_date)
  )

  pooled <- fitted$pooled_q %>%
    dplyr::select(h, lower90, lower50, upper50, upper90) %>%
    dplyr::rename_with(~ paste0("pool_", .x), -h)

  point %>%
    # country-specific offsets where available...
    dplyr::left_join(
      dplyr::select(fitted$error_q, iso3, h, lower90, lower50, upper50, upper90),
      by = c("iso3", "horizon" = "h")
    ) %>%
    # ...pooled offsets as the fallback
    dplyr::left_join(pooled, by = c("horizon" = "h")) %>%
    dplyr::mutate(
      lower90 = dplyr::coalesce(lower90, pool_lower90),
      lower50 = dplyr::coalesce(lower50, pool_lower50),
      upper50 = dplyr::coalesce(upper50, pool_upper50),
      upper90 = dplyr::coalesce(upper90, pool_upper90),
      .pred         = pmax(0, .pred),
      .pred_lower50 = pmax(0, .pred + lower50),
      .pred_upper50 = pmax(0, .pred + upper50),
      .pred_lower90 = pmax(0, .pred + lower90),
      .pred_upper90 = pmax(0, .pred + upper90)
    ) %>%
    dplyr::select(dplyr::all_of(forecast_output_cols))
}

# ---- diagnose ------------------------------------------------
naive_diagnose <- function(fitted, train_df = NULL, spec = fitted$spec) {
  lv <- fitted$last_value
  countries <- unique(fitted$valued$iso3)
  h1 <- 1L

  own_intervals <- fitted$error_q %>%
    dplyr::filter(h == h1) %>%
    dplyr::pull(iso3)
  n_pooled <- length(setdiff(countries, own_intervals))
  short_hist <- sum(lv$n_valued < 13L)

  list(
    model                        = "naive",
    method                       = spec$method,
    n_countries                  = length(countries),
    n_countries_no_last_value    = sum(is.na(lv$last_cases)),
    n_countries_short_history    = short_hist,
    n_countries_pooled_intervals = n_pooled,
    median_last_value            = stats::median(lv$last_cases, na.rm = TRUE),
    pass                         = all(!is.na(lv$last_cases)),
    notes = sprintf(
      "%s baseline; %d/%d countries use pooled interval errors at lead 1; %d have < 13 valued months",
      spec$method, n_pooled, length(countries), short_hist
    )
  )
}

# ---- model object -------------------------------------------
naive_model <- new_forecast_model(
  name     = "naive",
  spec     = naive_spec,
  fit      = naive_fit,
  predict  = naive_predict,
  diagnose = naive_diagnose
)
