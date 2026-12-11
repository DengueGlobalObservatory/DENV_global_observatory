#' ---
#' title: "00_process_climate_data_functions"
#' author: "K Joshi"
#' 
#' ---
#' 
#' Overview: 
#' =========
#'
#' Process climate data
#' 
#' Timeline:
#' =========
#' 28-08-2026: Add legacy six two-month season-phase summaries alongside
#'             season-month summaries.
#' 

#--------------- Temperature for changes in transmissibility 

apply_quadratic_transformation <- function(temp, tmin, tmax, q){
  
  ifelse(temp <= tmin | temp >= tmax,
         0,
         -q * temp * (temp - tmin) * (temp - tmax))
  
}

calulate_aegypti_transmission_suitability <- function(temp){
  
  # Define life history traits
  biting_rate <- apply_briere_transformation(temp, tmin = 13.8, tmax = 40, q = 2.02e-4) # a
  transmission_prob <- apply_briere_transformation(temp, tmin = 17.2, tmax = 35.8, q = 8.33e-4) # b
  infection_prob <- apply_briere_transformation(temp, tmin = 12.7, tmax = 37.4, q = 4.88e-4) # c
  lifespan <- apply_quadratic_transformation(temp, tmin = 9.0, tmax = 37.7, q = 1.44e-1)
  mortality_rate <- 1 / lifespan
  parasite_devo_rate <- apply_briere_transformation(temp, tmin = 10.3, tmax = 45.6, q = 6.13e-5)
  
  fecundity <- apply_briere_transformation(temp, tmin = 14.7, tmax = 34.4, q = 8.16e-3)
  mosquito_dev_rate <- apply_briere_transformation(temp, tmin = 11.6, tmax = 39.1, q = 7.83e-5)
  immature_survival <- apply_quadratic_transformation(temp, tmin = 13.6, tmax = 38.3, q = 5.99e-3)
  
  # Calculate mosquito abundance 
  mosquito_abundance <- (fecundity * immature_survival * mosquito_dev_rate) / (mortality_rate) ^ 2

  r0 <- ((biting_rate ^ 2) * transmission_prob * infection_prob * exp(-mortality_rate / parasite_devo_rate) * mosquito_abundance) / mortality_rate 
 
  return(r0) 
}

calculate_rel_suitability <- function(x, denom) {
  ifelse(denom == 0, 0, x / denom)
}

season_phase_months <- lapply(seq(1, 12, by = 2), function(start_month) {
  start_month:(start_month + 1)
})

summarise_all_months_trans_ave_one_season <- function(thermal, sm) {
  cols <- character(0)
  vals <- list()
  for (i in 1:12) {
    x <- thermal[sm == i]
    nm <- paste0("season_month_", i, "_ave_trans_suitability")
    cols <- c(cols, nm)
    vals[[i]] <- round(mean(x), digits = 3)
  }
  rlang::set_names(vals, cols) |>
    tibble::as_tibble()
}

average_thermal_suitability_by_season_month <- function(seasons_clim_df) {
  if (!"thermal_transmission_suitability" %in% colnames(seasons_clim_df)) {
    stop("No column named thermal_transmission_suitability present in input df - REVIEW")
  }
  
  prep <- seasons_clim_df %>%
    group_by(iso3, rne_iso_code, mesoregion_number) %>%
    mutate(
      mean_low_month = unique(calendar_month[season_month == 1]),
      Year = year(date),
      season = case_when(
        calendar_month >= mean_low_month ~ paste0(Year, "/", (Year + 1)),
        calendar_month < mean_low_month ~ paste0((Year - 1), "/", Year)
      )
    ) %>%
    ungroup()
  
  month_ave_trans_suitability <- prep %>%
    dplyr::group_by(iso3, rne_iso_code, mesoregion_number, season) %>%
    dplyr::summarise(
      out = list(
        summarise_all_months_trans_ave_one_season(
          thermal_transmission_suitability,
          season_month
        )
      ),
      .groups = "drop"
    ) %>%
    tidyr::unnest(out)
  
  ave_cols <- paste0("season_month_", 1:12, "_ave_trans_suitability")
  temp_cols <- paste0("season_month_", 1:12, "_temp_trans_suitability")
  
  month_ave_trans_suitability %>%
    ungroup() %>%
    group_by(iso3, rne_iso_code, mesoregion_number) %>%
    mutate(
      max_location_suitability = pmax(
        !!!rlang::syms(ave_cols),
        na.rm = TRUE
      )
    ) %>%
    ungroup() %>%
    mutate(
      across(
        all_of(ave_cols),
        ~ calculate_rel_suitability(.x, max_location_suitability)
      )
    ) %>%
    rename_with(
      ~ sub("_ave_trans_suitability$", "_temp_trans_suitability", .x),
      all_of(ave_cols)
    ) %>%
    dplyr::select(
      iso3, rne_iso_code, mesoregion_number, season,
      dplyr::all_of(temp_cols)
    ) %>%
    distinct()
}

summarise_all_phases_trans_ave_one_season <- function(thermal, sm) {
  cols <- character(0)
  vals <- list()
  for (i in seq_along(season_phase_months)) {
    x <- thermal[sm %in% season_phase_months[[i]]]
    nm <- paste0("season_phase_", i, "_ave_trans_suitability")
    cols <- c(cols, nm)
    vals[[i]] <- round(mean(x), digits = 3)
  }
  rlang::set_names(vals, cols) |>
    tibble::as_tibble()
}

average_thermal_suitability_by_season_phase <- function(seasons_clim_df) {
  if (!"thermal_transmission_suitability" %in% colnames(seasons_clim_df)) {
    stop("No column named thermal_transmission_suitability present in input df - REVIEW")
  }

  prep <- seasons_clim_df %>%
    group_by(iso3, rne_iso_code, mesoregion_number) %>%
    mutate(
      mean_low_month = unique(calendar_month[season_month == 1]),
      Year = year(date),
      season = case_when(
        calendar_month >= mean_low_month ~ paste0(Year, "/", (Year + 1)),
        calendar_month < mean_low_month ~ paste0((Year - 1), "/", Year)
      )
    ) %>%
    ungroup()

  phase_ave_trans_suitability <- prep %>%
    group_by(iso3, rne_iso_code, mesoregion_number, season) %>%
    summarise(
      out = list(
        summarise_all_phases_trans_ave_one_season(
          thermal_transmission_suitability,
          season_month
        )
      ),
      .groups = "drop"
    ) %>%
    unnest(out)

  ave_cols <- paste0(
    "season_phase_", seq_along(season_phase_months),
    "_ave_trans_suitability"
  )
  phase_temp_cols <- paste0(
    "season_phase_", seq_along(season_phase_months),
    "_temp_trans_suitability"
  )

  phase_ave_trans_suitability %>%
    ungroup() %>%
    group_by(iso3, rne_iso_code, mesoregion_number) %>%
    mutate(
      max_location_suitability = pmax(
        !!!rlang::syms(ave_cols),
        na.rm = TRUE
      )
    ) %>%
    ungroup() %>%
    mutate(
      across(
        all_of(ave_cols),
        ~ calculate_rel_suitability(.x, max_location_suitability)
      )
    ) %>%
    rename_with(
      ~ sub("_ave_trans_suitability$", "_temp_trans_suitability", .x),
      all_of(ave_cols)
    ) %>%
    dplyr::select(
      iso3, rne_iso_code, mesoregion_number, season,
      dplyr::all_of(phase_temp_cols)
    ) %>%
    distinct()
}

#--------------- Temperature for growing degree days

# Briere transformation 
apply_briere_transformation <- function(temp, tmin, tmax, q){
  
  ifelse(temp <= tmin | temp >= tmax,
         0,
         q * temp * (temp - tmin) * ((tmax - temp)^0.5))
}

# Number of growing degree days in season month - helper
summarise_all_months_gdd_one_season <- function(gdd, sm) {
  cols <- character(0)
  vals <- list()
  for (i in 1:12) {
    x <- gdd[sm == i]
    nm <- paste0("season_month_", i, "_gdd")
    cols <- c(cols, nm)
    vals[[i]] <- sum(x)
  }
  rlang::set_names(vals, cols) |>
    tibble::as_tibble()
}

# Number of growing degree days in season month - wrapper
extract_gdd_by_season_month <- function(seasons_clim_df) {
  prep <- seasons_clim_df %>%
    group_by(iso3, rne_iso_code, mesoregion_number) %>%
    mutate(
      mean_low_month = unique(calendar_month[season_month == 1]),
      Year = year(date),
      season = case_when(
        calendar_month >= mean_low_month ~ paste0(Year, "/", (Year + 1)),
        calendar_month < mean_low_month ~ paste0((Year - 1), "/", Year)
      )
    ) %>%
    ungroup()
  
  prep %>%
    dplyr::group_by(iso3, rne_iso_code, mesoregion_number, season) %>%
    dplyr::summarise(
      out = list(summarise_all_months_gdd_one_season(gdd, season_month)),
      .groups = "drop"
    ) %>%
    tidyr::unnest(out) %>%
    dplyr::distinct()
}

summarise_all_phases_gdd_one_season <- function(gdd, sm) {
  cols <- character(0)
  vals <- list()
  for (i in seq_along(season_phase_months)) {
    x <- gdd[sm %in% season_phase_months[[i]]]
    nm <- paste0("season_phase_", i, "_gdd")
    cols <- c(cols, nm)
    vals[[i]] <- sum(x)
  }
  rlang::set_names(vals, cols) |>
    tibble::as_tibble()
}

extract_gdd_by_season_phase <- function(seasons_clim_df) {
  prep <- seasons_clim_df %>%
    group_by(iso3, rne_iso_code, mesoregion_number) %>%
    mutate(
      mean_low_month = unique(calendar_month[season_month == 1]),
      Year = year(date),
      season = case_when(
        calendar_month >= mean_low_month ~ paste0(Year, "/", (Year + 1)),
        calendar_month < mean_low_month ~ paste0((Year - 1), "/", Year)
      )
    ) %>%
    ungroup()

  prep %>%
    dplyr::group_by(iso3, rne_iso_code, mesoregion_number, season) %>%
    dplyr::summarise(
      out = list(
        summarise_all_phases_gdd_one_season(gdd, season_month)
      ),
      .groups = "drop"
    ) %>%
    tidyr::unnest(out) %>%
    dplyr::distinct()
}

#--------------- Precipitation  

# Helpers (months: one or more season months; spells within that window)
ppt_month_metrics <- function(ppt, sm, months, thresh) {
  x <- ppt[sm %in% months]
  if (!length(x)) {
    return(c(
      tot_ppt_mm = NA_real_,
      rainy_days = NA_real_,
      longest_rainy_spell = NA_real_,
      longest_dry_spell = NA_real_
    ))
  }
  
  rl_r <- rle(x >= thresh)
  longest_rain <- if (!any(rl_r$values)) 0 else max(rl_r$lengths[rl_r$values])
  rl_d <- rle(x < thresh)
  longest_dry <- if (!any(rl_d$values)) 0 else max(rl_d$lengths[rl_d$values])

  c(
    tot_ppt_mm = sum(x, na.rm = TRUE),
    rainy_days = sum(x >= thresh, na.rm = TRUE),
    longest_rainy_spell = longest_rain,
    longest_dry_spell = longest_dry
  )
}

summarise_all_months_ppt_one_season <- function(ppt, sm, thresh) {
  stat_names <- c("tot_ppt_mm", "rainy_days", "longest_rainy_spell", "longest_dry_spell")
  
  cols <- character(0)
  vals <- list()
  for (i in 1:12) {
    m <- ppt_month_metrics(ppt, sm, i, thresh)
    for (j in seq_along(m)) {
      nm <- paste0("season_month_", i, "_", stat_names[j])
      cols <- c(cols, nm)
      vals[[length(vals) + 1]] <- m[[j]]
    }
  }
  rlang::set_names(vals, cols) |>
    tibble::as_tibble()
}

summarise_all_phases_ppt_one_season <- function(ppt, sm, thresh) {
  stat_names <- c(
    "tot_ppt_mm",
    "rainy_days",
    "longest_rainy_spell",
    "longest_dry_spell"
  )

  cols <- character(0)
  vals <- list()
  for (i in seq_along(season_phase_months)) {
    m <- ppt_month_metrics(ppt, sm, season_phase_months[[i]], thresh)
    for (j in seq_along(m)) {
      nm <- paste0("season_phase_", i, "_", stat_names[j])
      cols <- c(cols, nm)
      vals[[length(vals) + 1]] <- m[[j]]
    }
  }
  rlang::set_names(vals, cols) |>
    tibble::as_tibble()
}

calculate_rainfall_summaries <- function(seasons_clim_df, rainy_day_thresh_mm) {
  thresh <- rainy_day_thresh_mm
  
  prep <- seasons_clim_df %>%
    dplyr::group_by(iso3, rne_iso_code, mesoregion_number) %>%
    dplyr::mutate(
      mean_low_month = unique(calendar_month[season_month == 1]),
      Year = lubridate::year(date),
      season = dplyr::case_when(
        calendar_month >= mean_low_month ~ paste0(Year, "/", Year + 1),
        calendar_month < mean_low_month ~ paste0(Year - 1, "/", Year)
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(iso3, rne_iso_code, mesoregion_number, season, date)
  
  prep %>%
    dplyr::group_by(iso3, rne_iso_code, mesoregion_number, season) %>%
    dplyr::summarise(
      out = list(
        summarise_all_months_ppt_one_season(
          mean_precipitation_mm,
          season_month,
          thresh
        )
      ),
      .groups = "drop"
    ) %>%
    tidyr::unnest(out) %>%
    dplyr::distinct()
}

calculate_rainfall_summaries_by_season_phase <- function(
    seasons_clim_df,
    rainy_day_thresh_mm
) {
  thresh <- rainy_day_thresh_mm

  prep <- seasons_clim_df %>%
    group_by(iso3, rne_iso_code, mesoregion_number) %>%
    mutate(
      mean_low_month = unique(calendar_month[season_month == 1]),
      Year = year(date),
      season = case_when(
        calendar_month >= mean_low_month ~ paste0(Year, "/", Year + 1),
        calendar_month < mean_low_month ~ paste0(Year - 1, "/", Year)
      )
    ) %>%
    ungroup() %>%
    arrange(iso3, rne_iso_code, mesoregion_number, season, date)

  prep %>%
    group_by(iso3, rne_iso_code, mesoregion_number, season) %>%
    summarise(
      out = list(
        summarise_all_phases_ppt_one_season(
          mean_precipitation_mm,
          season_month,
          thresh
        )
      ),
      .groups = "drop"
    ) %>%
    unnest(out) %>%
    distinct()
}

#--------------- Add temporal identifiers 

add_temporal_identifiers <- function(daily_clim_df, temporal_identifiers, join_cols, clim_col){
  
  if(sum(names(daily_clim_df) %in% clim_col) == 0){
    stop("clim_col not present in daily_clim_df - REVIEW")
  }
  
  daily_clim_clean <- left_join(temporal_identifiers, 
                                daily_clim_df, 
                                by = join_cols) %>% 
    distinct()
  
  for (col in clim_col) {
    if (any(is.na(daily_clim_clean[[col]]))) {
      print(paste0("NAs in ", col, " column of daily_clim_clean - REVIEW"))
    }
  }
  
  if(any(is.na(daily_clim_clean$season_month))){
    print("NAs in season_month column of daily_clim_clean - REVIEW")}
  
  if(any(add_count(daily_clim_clean, iso3, rne_iso_code, mesoregion_number, date)$n > 1)){
    print("Some days in output df are duplicated - REVIEW")}
  
  return(daily_clim_clean)
}
