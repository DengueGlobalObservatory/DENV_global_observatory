#!/usr/bin/env Rscript

#' ---
#' title: "02_data_summary"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Characterise the training panel by country and by region, and assign the
#' provisional scenario strata the Stage 1 backtest will be sliced on.
#'
#' **Per country:** coverage (complete seasons, months, span), data composition
#' (observed / corrected / estimated share), magnitude (mean / median / max
#' monthly cases, CV, zero-month fraction), seasonality shape read from the
#' mean seasonal profile (`DENV_average_season.csv`):
#'   - seasonal_concentration : HHI of the mean monthly proportions
#'                              (1/12 ~ flat, -> 1 as one month dominates)
#'   - peak_to_trough_ratio   : mean peak month / mean trough month
#'   - peak_month, top3_month_share
#' and land area (km^2) from the country outline geometry (`base_map.gpkg`),
#' equal-area projected (World Mollweide, ESRI:54009) before `sf::st_area()`.
#'
#' **Provisional strata (thresholds in 00_config.R, flagged `strata_provisional`):**
#'   - seasonality_signal : Kishen Joshi's cluster (`seasonality_cluster_ref`) -
#'                          each country's most common cluster across seasons.
#'                          Nominal (Cluster1/2/3), not ordered.
#'   - endemicity         : endemic if mean monthly cases, complete seasons and
#'                          zero-month fraction all clear their cut-points;
#'                          otherwise emerging
#'   - size_class         : land-area class, `cut()` on `size_breaks` /
#'                          `size_labels` (00_config.R) - edit the breaks or the
#'                          class count there.
#'
#' Input : Output/forecasting/training_data/training_panel_<snapshot_date>.csv
#'         Output/<snapshot_date>/DENV_average_season.csv
#'         Assets/Stable/OD_maps/base_map.gpkg  (country_geo_ref)
#'         Output/forecasting/data_summary/3k_cluster_assignments.csv (seasonality_cluster_ref)
#' Output: Output/forecasting/data_summary/{summary_country,summary_region,strata_country}.csv
#'
#' Timeline:
#' ========
#' 02-09-2026: Created. Stage 0 scaffold.
#' 10-09-2026: Added the country-size (land area, km^2) sensitivity stratum.
#' 17-09-2026: seasonality_signal now comes from Kishen's clusters, not a
#'   tertile split of seasonal_concentration (kept as a descriptive stat only).
#'   Countries missing from the cluster file get seasonality_signal = NA.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(sf)
  library(cli)
})

# ---- Define project configs ----------------------------------------
source("Scripts/forecasting/00_config.R")

if (length(size_breaks) != length(size_labels) + 1L) {
  cli::cli_abort(
    "00_config.R: {.code size_breaks} must have one more element than {.code size_labels}."
  )
}

panel_path <- file.path(forecast_out, "training_data",
                        paste0("training_panel_", snapshot_date, ".csv"))

for (f in c(panel_path, seasonal_profile, country_geo_ref)) {
  if (!file.exists(f)) {
    cli::cli_abort(c(
      "Required input not found: {.path {f}}.",
      "i" = "Run {.path Scripts/forecasting/01_prepare_training_data.R} first."
    ))
  }
}
#---check: the seasonality cluster file exists (an external drop, not produced
# by this pipeline, so checked separately from the inputs above)
if (!file.exists(seasonality_cluster_ref)) {
  cli::cli_abort(c(
    "Seasonality cluster file not found: {.path {seasonality_cluster_ref}}.",
    "i" = "Set {.code seasonality_cluster_ref} in 00_config.R."
  ))
}

out_dir <- file.path(forecast_out, "data_summary")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

panel <- read_csv(panel_path, show_col_types = FALSE)
profile <- read_csv(seasonal_profile, show_col_types = FALSE) %>%
  dplyr::mutate(iso3 = str_to_upper(iso3))

# ---- Coverage and composition (per country) ----------------------
valued <- panel %>% dplyr::filter(!is.na(cases))

complete_seasons <- panel %>%
  dplyr::filter(!is.na(season)) %>%
  dplyr::group_by(iso3, season) %>%
  dplyr::summarise(n_month = dplyr::n_distinct(season_nMonth), .groups = "drop") %>%
  dplyr::filter(n_month == 12L) %>%
  dplyr::group_by(iso3) %>%
  dplyr::summarise(
    n_complete_seasons = dplyr::n(),
    first_season       = min(season),
    last_season        = max(season),
    .groups            = "drop"
  )

coverage <- valued %>%
  dplyr::group_by(iso3, country, region) %>%
  dplyr::summarise(
    first_date    = min(date),
    last_date     = max(date),
    n_months      = dplyr::n(),
    n_observed    = sum(data_status == "observed"),
    n_corrected   = sum(data_status == "corrected"),
    n_estimated   = sum(data_status == "estimated"),
    .groups       = "drop"
  ) %>%
  dplyr::mutate(
    span_years    = as.numeric(last_date - first_date) / 365.25,
    pct_estimated = n_estimated / n_months
  )

n_gap <- panel %>%
  dplyr::filter(data_status == "gap") %>%
  dplyr::count(iso3, name = "n_gap_months")

# ---- Magnitude (per country) ----------------------------------
magnitude <- valued %>%
  dplyr::group_by(iso3) %>%
  dplyr::summarise(
    total_cases          = sum(cases),
    mean_monthly_cases   = mean(cases),
    median_monthly_cases = median(cases),
    max_monthly_cases    = max(cases),
    cv_monthly           = ifelse(mean(cases) > 0, sd(cases) / mean(cases), NA_real_),
    zero_month_fraction  = mean(cases == 0),
    .groups              = "drop"
  )

# ---- Seasonality shape (from the mean seasonal profile) --------
seasonality <- profile %>%
  dplyr::group_by(iso3) %>%
  dplyr::summarise(
    prop_sum              = sum(Ave_monthly_proportion, na.rm = TRUE),
    seasonal_concentration = sum(Ave_monthly_proportion^2, na.rm = TRUE),
    top3_month_share      = sum(sort(Ave_monthly_proportion, decreasing = TRUE)[1:3], na.rm = TRUE),
    peak_month            = Month[which.max(Ave_season_monthly_cases)],
    .peak                 = max(Ave_season_monthly_cases, na.rm = TRUE),
    .trough               = min(Ave_season_monthly_cases, na.rm = TRUE),
    .groups               = "drop"
  ) %>%
  dplyr::mutate(
    peak_to_trough_ratio = dplyr::if_else(.trough > 0, .peak / .trough, NA_real_)
  ) %>%
  dplyr::select(-.peak, -.trough)

bad_prop <- seasonality %>% dplyr::filter(abs(prop_sum - 1) > 0.01)
if (nrow(bad_prop) > 0) {
  cli::cli_warn("Mean seasonal proportions do not sum to ~1 for: {.val {bad_prop$iso3}}.")
}
seasonality <- seasonality %>% dplyr::select(-prop_sum)

# ---- Seasonality cluster (per country, mode across seasons) --------------
# RNE_iso_code is non-NA on sub-national rows (Brazil mesoregions, Vietnamese/
# Thai provinces, ...) - drop those, keep country-level only.
cluster_raw <- read_csv(seasonality_cluster_ref, show_col_types = FALSE) %>%
  dplyr::filter(is.na(RNE_iso_code)) %>%
  dplyr::mutate(iso3 = str_to_upper(iso3))

# Most common cluster per country; ties broken by the most recent season.
seasonality_cluster <- cluster_raw %>%
  dplyr::count(iso3, cluster, name = "n_seasons_in_cluster") %>%
  dplyr::left_join(
    cluster_raw %>%
      dplyr::group_by(iso3) %>%
      dplyr::filter(season == max(season)) %>%
      dplyr::ungroup() %>%
      dplyr::select(iso3, latest_cluster = cluster),
    by = "iso3"
  ) %>%
  dplyr::group_by(iso3) %>%
  dplyr::filter(n_seasons_in_cluster == max(n_seasons_in_cluster)) %>%
  dplyr::arrange(dplyr::desc(cluster == latest_cluster), .by_group = TRUE) %>%
  dplyr::slice(1) %>%
  dplyr::ungroup() %>%
  dplyr::transmute(iso3, seasonality_signal = cluster)

# ---- Land area (per country) ---------------------------------
# One area per iso3 from the country outline geometry, equal-area projected
# (World Mollweide) so st_area() is metric. Polygons for the smallest island
# states are coarse at this map resolution and slightly under-state their area -
# immaterial to a class split. Multi-part territories are summed.
country_area <- sf::st_read(country_geo_ref, quiet = TRUE) %>%
  dplyr::filter(!is.na(iso_a3), iso_a3 != "-99") %>%
  sf::st_transform("ESRI:54009") %>%
  dplyr::mutate(.area_km2 = as.numeric(sf::st_area(.)) / 1e6) %>%
  sf::st_drop_geometry() %>%
  dplyr::group_by(iso3 = str_to_upper(iso_a3)) %>%
  dplyr::summarise(country_area_km2 = sum(.area_km2), .groups = "drop")

missing_area <- setdiff(unique(coverage$iso3), country_area$iso3)
if (length(missing_area) > 0) {
  cli::cli_warn("No land area for: {.val {missing_area}} - size_class will be NA.")
}

# ---- Assemble the country summary --------------------------
summary_country <- coverage %>%
  dplyr::left_join(complete_seasons, by = "iso3") %>%
  dplyr::left_join(n_gap, by = "iso3") %>%
  dplyr::left_join(magnitude, by = "iso3") %>%
  dplyr::left_join(seasonality, by = "iso3") %>%
  dplyr::left_join(seasonality_cluster, by = "iso3") %>%
  dplyr::left_join(country_area, by = "iso3") %>%
  dplyr::mutate(
    n_complete_seasons = tidyr::replace_na(n_complete_seasons, 0L),
    n_gap_months       = tidyr::replace_na(n_gap_months, 0L)
  )

#---log: which countries got no cluster match, if any
missing_cluster <- summary_country %>% dplyr::filter(is.na(seasonality_signal)) %>% dplyr::pull(iso3)
if (length(missing_cluster) > 0) {
  cli::cli_warn("No seasonality cluster for: {.val {missing_cluster}} - seasonality_signal will be NA.")
}

# ---- Provisional scenario strata --------------------------
summary_country <- summary_country %>%
  dplyr::mutate(
    endemicity = dplyr::if_else(
      mean_monthly_cases  >= endemic_min_mean_cases &
        n_complete_seasons >= endemic_min_seasons &
        zero_month_fraction <  endemic_max_zero_fraction,
      "endemic", "emerging"
    ),
    size_class = cut(
      country_area_km2,
      breaks = size_breaks, labels = size_labels, right = FALSE
    ),
    strata_provisional = TRUE
  ) %>%
  dplyr::arrange(region, dplyr::desc(mean_monthly_cases))

# ---- Region summary ---------------------------------------
# size_class counts per region, driven entirely by size_labels (add/remove a
# class in 00_config.R and this follows with no edit here).
region_size_counts <- summary_country %>%
  dplyr::count(region, size_class, .drop = FALSE) %>%
  tidyr::pivot_wider(
    names_from = size_class, values_from = n,
    values_fill = 0L, names_prefix = "n_size_"
  )

# seasonality_signal counts per region - whatever cluster labels are present.
region_signal_counts <- summary_country %>%
  dplyr::count(region, seasonality_signal) %>%
  tidyr::pivot_wider(
    names_from = seasonality_signal, values_from = n,
    values_fill = 0L, names_prefix = "n_signal_"
  )

summary_region <- summary_country %>%
  dplyr::group_by(region) %>%
  dplyr::summarise(
    n_countries          = dplyr::n(),
    total_cases          = sum(total_cases),
    median_country_mean  = median(mean_monthly_cases),
    n_endemic            = sum(endemicity == "endemic"),
    n_emerging           = sum(endemicity == "emerging"),
    seasons_min          = min(n_complete_seasons),
    seasons_median       = median(n_complete_seasons),
    seasons_max          = max(n_complete_seasons),
    .groups              = "drop"
  ) %>%
  dplyr::left_join(region_size_counts, by = "region") %>%
  dplyr::left_join(region_signal_counts, by = "region") %>%
  dplyr::arrange(dplyr::desc(total_cases))

# ---- Strata key (focused join table for scoring) ---------
strata_country <- summary_country %>%
  dplyr::select(
    iso3, country, region, seasonality_signal, endemicity, size_class,
    seasonal_concentration, mean_monthly_cases, n_complete_seasons,
    zero_month_fraction, country_area_km2, strata_provisional
  )

# ---- Write -----------------------------------------------
write_csv(summary_country, file.path(out_dir, "summary_country.csv"))
write_csv(summary_region,  file.path(out_dir, "summary_region.csv"))
write_csv(strata_country,  file.path(out_dir, "strata_country.csv"))

# ---- Console summary ------------------------------------
cli::cli_h2("Data summary written")
cli::cli_inform(c(
  "*" = "{.path {file.path(out_dir, 'summary_country.csv')}}  ({nrow(summary_country)} countries)",
  "*" = "{.path {file.path(out_dir, 'summary_region.csv')}}",
  "*" = "{.path {file.path(out_dir, 'strata_country.csv')}}"
))

cli::cli_h3("seasonality_signal cluster sizes (Kishen Joshi's seasonality clusters)")
summary_country %>%
  dplyr::count(seasonality_signal, name = "n_countries") %>%
  as.data.frame() %>%
  print(row.names = FALSE)

cli::cli_h3("land-area class break-points (km^2)")
cli::cli_inform(paste(size_labels, "<", format(size_breaks[-1], big.mark = ",", scientific = FALSE), collapse = " | "))

cli::cli_h3("provisional strata: seasonality_signal x endemicity")
summary_country %>%
  dplyr::count(seasonality_signal, endemicity) %>%
  tidyr::pivot_wider(names_from = endemicity, values_from = n, values_fill = 0L) %>%
  as.data.frame() %>%
  print(row.names = FALSE)

cli::cli_h3("provisional strata: size_class x endemicity")
summary_country %>%
  dplyr::count(size_class, endemicity, .drop = FALSE) %>%
  tidyr::pivot_wider(names_from = endemicity, values_from = n, values_fill = 0L) %>%
  as.data.frame() %>%
  print(row.names = FALSE)

cli::cli_h3("by region")
summary_region %>%
  dplyr::select(region, n_countries, n_endemic, n_emerging, seasons_median, total_cases) %>%
  as.data.frame() %>%
  print(row.names = FALSE)
