#' ---
#' title: "02_10_generate_abs_exposure_df"
#' author: "K Joshi"
#' 
#' ---
#' 
#' Overview: 
#' =========
#'
#' Generate absolute exposure df (climate, recent population, cluster).
#'    
#' Timeline:
#' =========
#' 26-08-2026: Save abs exposures only; response join moved to 02_11.
#' 28-08-2026: Generate season-month and six two-month season-phase climate
#'             exposures.

library(tidyverse)

#--------------- Load data and functions ----

source("scripts/functions/00_load_most_recent_file.R")
source("scripts/functions/data_prep/00_process_climate_data_functions.R")
source("scripts/functions/data_prep/00_generate_exposure_response_df_functions.R")

#----- Climate data

daily_temp <- load_most_recent_file("results/02_09_extract_climate_data/", "daily_temp.csv")
daily_ppt <- load_most_recent_file("results/02_09_extract_climate_data/", "daily_precipitation.csv") 

#----- Seasons data

seasonal_alignment <- new.env()
source("scripts/02_06_seasonal_alignment.R",
       local = seasonal_alignment)

# Pre-exclusion criteria application
seasons_data_full <- seasonal_alignment$seasons_data_full

# Following spatial exclusion criteria application
seasons_exclusion_df <- seasonal_alignment$season_aligned_spatial_exclusion_df

#----- Seasonal clusters 
seasonal_cluster <- read_csv("data/seasonal_clusters/3k_cluster_assignments.csv")
ave_season_cluster <- read_csv("data/seasonal_clusters/3k_cluster_average_season_clean.csv")

#--------------- Generate calendar month - season month mapping by location ----
temporal_seasonal_alignment <- seasons_exclusion_df %>% 
  dplyr::select(iso3, rne_iso_code, mesoregion_number, calendar_month, season_month) %>% 
  distinct() 

#--------------- Process temperature data to generate temp indices ----

#----- Apply transformations
briere_tmin <- 13
briere_tmax <- 36

daily_temp_indices <- daily_temp %>% 
  mutate(
    gdd = apply_briere_transformation(temp = mean_temp_celsius, tmin = briere_tmin, tmax = briere_tmax, q = 1),
    thermal_transmission_suitability = calulate_aegypti_transmission_suitability(temp = mean_temp_celsius),
    calendar_month = month(date)
  )

if(anyNA(daily_temp_indices$gdd)){
  stop("NAs in gdd column of daily_temp_indices - REVIEW")}

if(anyNA(daily_temp_indices$thermal_transmission_suitability)){
  stop("NAs in thermal_transmission_suitability column of daily_temp_indices - REVIEW")}

#----- Add temporal identifiers
daily_temp_indices_clean <- add_temporal_identifiers(daily_temp_indices, temporal_seasonal_alignment, 
                                                     join_cols = c("iso3", "rne_iso_code", "mesoregion_number", "calendar_month"),
                                                     clim_col = c("gdd", "thermal_transmission_suitability"))

#---------- Calculate GDD by season month
gdd_by_season_month <- extract_gdd_by_season_month(daily_temp_indices_clean) %>%
  filter(!season %in% c("1989/1990", "2025/2026"))

if(anyNA(select(gdd_by_season_month, starts_with("season_month") & ends_with("gdd")))){
  stop("NAs in at least one season_gdd col of gdd_by_season_month - REVIEW")}

#---------- Calculate GDD by season phase
gdd_by_season_phase <- extract_gdd_by_season_phase(daily_temp_indices_clean) %>%
  filter(!season %in% c("1989/1990", "2025/2026"))

if(anyNA(select(gdd_by_season_phase, starts_with("season_phase") & ends_with("gdd")))){
  stop("NAs in at least one season_gdd col of gdd_by_season_phase - REVIEW")}

#---------- Calculate relative r0/ transmission suitability by season month

#----- Generate curve to assess transmission-temp response curve 

temp_transmission_response_curve <- ggplot() + 
  geom_point(data = daily_temp_indices_clean, aes(x = mean_temp_celsius, y = thermal_transmission_suitability)) +
  labs(x = "Mean daily temperature", y = "Transmission suitability") + 
  theme_minimal() + 
  theme(axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

temp_transmission_response_curve_cropped <- ggplot() + 
  geom_point(data = daily_temp_indices_clean, aes(x = mean_temp_celsius, y = thermal_transmission_suitability)) +
  scale_x_continuous(limits = c(5, 40)) +
  labs(x = "Mean daily temperature", y = "Transmission suitability") + 
  theme_minimal() + 
  theme(axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

#----- Summarise transmission suitability by season month
seasons_trans_suitability_by_month <- average_thermal_suitability_by_season_month(daily_temp_indices_clean) %>%
  filter(!season %in% c("1989/1990", "2025/2026"))

if(anyNA(select(seasons_trans_suitability_by_month, starts_with("season_month")))){
  stop("NAs in relative r0 summaries by month cols of seasons_trans_suitability_by_month - REVIEW")}
  
#---------- Calculate relative r0/ transmission suitability by season phase
seasons_trans_suitability_by_phase <- average_thermal_suitability_by_season_phase(
  daily_temp_indices_clean
) %>%
  filter(!season %in% c("1989/1990", "2025/2026"))

if(anyNA(select(seasons_trans_suitability_by_phase, starts_with("season_phase")))){
  stop("NAs in relative r0 summaries by phase cols of seasons_trans_suitability_by_phase - REVIEW")}


#--------------- Process precipitation data ----

#----- Add temporal identifiers
daily_ppt_clean <- add_temporal_identifiers(daily_ppt %>% mutate(calendar_month = month(date)), 
                                            temporal_seasonal_alignment, 
                                            join_cols = c("iso3", "rne_iso_code", "mesoregion_number", "calendar_month"),
                                            clim_col = "mean_precipitation_mm")

#----- Process rainfall 
#' Total rainfall 
#' Number of rainy days per month
#' Number of dry days per month
#' Max continuous rainy days per month 
#' Max dry period 

seasons_ppt_by_month <- calculate_rainfall_summaries(daily_ppt_clean, rainy_day_thresh_mm = 1) %>%
  filter(!season %in% c("1989/1990", "2025/2026"))

if(anyNA(select(seasons_ppt_by_month, starts_with("season_month")))){
  stop("NAs in rainfall summaries by month cols of seasons_ppt_by_month - REVIEW")}
  
#---------- Calculate rainfall summaries by season phase
seasons_ppt_by_phase <- calculate_rainfall_summaries_by_season_phase(
  daily_ppt_clean,
  rainy_day_thresh_mm = 1
) %>%
  filter(!season %in% c("1989/1990", "2025/2026"))

if(anyNA(select(seasons_ppt_by_phase, starts_with("season_phase")))){
  stop("NAs in rainfall summaries by phase cols of seasons_ppt_by_phase - REVIEW")}

#--------------- Identify cases at start of season ----

cases_season_start <- seasons_exclusion_df %>% 
  filter(season_month == 1) %>% 
  select(iso3, country, adm_1_name, rne_iso_code, mesoregion_number, mesoregion_name, season, monthly_cases, monthly_cases_per_100000_pop, population_interpolated) %>% 
  rename(
    season_start_cases = monthly_cases,
    season_start_incid_per_100000_pop = monthly_cases_per_100000_pop,
    population = population_interpolated
    )

if(any(is.na(cases_season_start$season_start_cases))){
  stop("NAs in season_start_cases column of cases_season_start - REVIEW")}

if(any(is.na(cases_season_start$population))){
  stop("NAs in population column of cases_season_start - REVIEW")}


#--------------- Identify cases in previous season ----

season_start_population <- seasons_data_full %>%
  dplyr::filter(season_month == 1) %>%
  dplyr::select(iso3, rne_iso_code, mesoregion_number, season,
         population = population_interpolated)

prev_season_cases <- seasons_data_full %>% 
  group_by(iso3, rne_iso_code, mesoregion_number, season, s_res) %>% 
  summarise(
    total_season_cases = sum(monthly_cases),
    total_season_incid_per_100000_pop = sum(monthly_cases_per_100000_pop),
    .groups = "drop"
  ) %>% 
  left_join(season_start_population,
            by = c("iso3", "rne_iso_code", "mesoregion_number", "season")) %>%
  arrange(iso3, rne_iso_code, mesoregion_number, substr(season, 1, 4)) %>%
  group_by(iso3, rne_iso_code, mesoregion_number) %>%
  mutate(most_recent_prev_season =  dplyr::lag(season,  n = 1, default = NA)) %>% 
  filter(
    season != "1989/1990",
    most_recent_prev_season != "1989/1990"
  ) %>%
  mutate(
    season_gap = as.numeric(substr(season, 1, 4)) - as.numeric(substr(most_recent_prev_season, 1, 4)),
    prev_season_cases = case_when(season_gap == 1 ~ dplyr::lag(total_season_cases, n = 1, default = NA),
                                  season_gap != 1 ~ NA),
    prev_season_incid_per_100000_pop = case_when(
      season_gap == 1 ~ dplyr::lag(total_season_incid_per_100000_pop, n = 1, default = NA),
      season_gap != 1 ~ NA
    ),
    prev_season_population = case_when(
      season_gap == 1 ~ dplyr::lag(population, n = 1, default = NA),
      season_gap != 1 ~ NA_real_
    )
  ) %>% 
  mutate(
    prev_season_cases = case_when(is.na(prev_season_cases) & s_res %in% c("admin0", "brazil_mesoregion") ~ 0,
                                  TRUE ~ prev_season_cases),
    prev_season_incid_per_100000_pop = case_when(
      is.na(prev_season_incid_per_100000_pop) & s_res %in% c("admin0", "brazil_mesoregion") ~ 0,
      TRUE ~ prev_season_incid_per_100000_pop
    )
  ) 

sum(is.na(prev_season_cases$prev_season_cases))

#' 470 NAs 

prev_season_cases_fin <- prev_season_cases %>% 
  dplyr::filter(!is.na(prev_season_cases)) %>%
  dplyr::filter(is.na(prev_season_population) | prev_season_cases <= prev_season_population) %>%
  dplyr::select(iso3, rne_iso_code, mesoregion_number, s_res, season,
                total_season_cases, prev_season_cases, prev_season_incid_per_100000_pop)


#--------------- Combine exposures ----

#----- Climate by season month
climate_exposures_df <- list(
  gdd_by_season_month,
  seasons_trans_suitability_by_month,
  seasons_ppt_by_month
) %>%
  reduce(left_join, by = c("iso3", "rne_iso_code", "mesoregion_number", "season"))

if(anyNA(select(climate_exposures_df,starts_with("season_month")))){
  stop("NAs in climate summary cols of climate_exposures_df - REVIEW")}

#----- Climate by season phase
phase_climate_exposures_df <- list(
  gdd_by_season_phase,
  seasons_trans_suitability_by_phase,
  seasons_ppt_by_phase
) %>%
  reduce(left_join, by = c("iso3", "rne_iso_code", "mesoregion_number", "season"))

if(anyNA(select(phase_climate_exposures_df, starts_with("season_phase")))){
  stop("NAs in climate summary cols of phase_climate_exposures_df - REVIEW")}

expected_phase_climate_cols <- tidyr::expand_grid(
  phase = 1:6,
  stem = c(
    "gdd",
    "temp_trans_suitability",
    "tot_ppt_mm",
    "rainy_days",
    "longest_rainy_spell",
    "longest_dry_spell"
  )
) %>%
  dplyr::transmute(
    col = paste0("season_phase_", phase, "_", stem)
  ) %>%
  dplyr::pull(col)

missing_phase_climate_cols <- setdiff(
  expected_phase_climate_cols,
  names(phase_climate_exposures_df)
)
if (length(missing_phase_climate_cols) > 0L) {
  stop(
    "Missing expected season-phase climate columns: ",
    paste(missing_phase_climate_cols, collapse = ", "),
    call. = FALSE
  )
}

#----- Combine both climate resolutions
all_climate_exposures_df <- left_join(
  climate_exposures_df,
  phase_climate_exposures_df,
  by = c("iso3", "rne_iso_code", "mesoregion_number", "season")
)

#----- Prev season cases and season start cases 
prev_start_chars <- inner_join(cases_season_start, prev_season_cases_fin, 
                              by = c("iso3", "rne_iso_code", "mesoregion_number", "season"))

if(anyNA(select(prev_start_chars, starts_with("prev_season") | starts_with("season_start")))){
  stop("NAs in prev season or season start cols of prev_start_chars df - REVIEW")}

#----- Combine climate and prev_start chars 
exposures_df <- left_join(prev_start_chars %>% dplyr::select(-country, -adm_1_name, -mesoregion_name),
                          all_climate_exposures_df,
                          by = c("iso3", "rne_iso_code", "mesoregion_number", "season"))


#--------------- Add cluster assignment ----

#----- Add cluster to exposure-response df 
seasonal_cluster_clean <- seasonal_cluster %>% 
  rename(rne_iso_code = RNE_iso_code,
         mesoregion_number = Mesorregião) %>%
  dplyr::select(iso3, rne_iso_code, mesoregion_number, season, cluster) 

exposures_cluster_df <- left_join(exposures_df, seasonal_cluster_clean,
                                  by = c("iso3", "rne_iso_code", "mesoregion_number", "season"))


#----- Identify which seasons and locations are missing cluster allocation
locations_missing_cluster <- exposures_cluster_df %>%
  dplyr::select(iso3, rne_iso_code, mesoregion_number, season, cluster) %>%
  distinct() %>%
  filter(is.na(cluster)) %>% 
  select(iso3, rne_iso_code, mesoregion_number, season)

seasons_data_cluster_missing <- right_join(seasons_exclusion_df,
                                           locations_missing_cluster,
                                           by = c("iso3", "rne_iso_code", "mesoregion_number", "season")) %>% 
  ungroup() %>% 
  group_by(iso3, rne_iso_code, mesoregion_number, season) %>% 
  mutate(monthly_prop = monthly_cases / sum(monthly_cases)) %>%
  ungroup()

#----- Assign cluster to missing seasons

# Identify average season 
new_clusters <- assign_cluster(seasons_data_cluster_missing, ave_season_cluster)

# Add missing cluster info 
seasonal_cluster_fin <- bind_rows(seasonal_cluster_clean, new_clusters)

exposures_cluster_fin_df <- left_join(exposures_cluster_df %>% select(-cluster),
                                      seasonal_cluster_fin,
                                      by = c("iso3", "rne_iso_code", "mesoregion_number", "season")) %>%
  add_highest_prop_cluster()

if(any(is.na(exposures_cluster_fin_df$cluster))){
  stop("NAs in cluster column of exposures_cluster_fin_df - REVIEW")
}

#----- Remove observations where total season cases > population
abs_exposures_df <- exposures_cluster_fin_df %>%
  filter(total_season_cases <= population) %>%
  select(-total_season_cases)

#--------------- Saving -----

dir_to_save <- paste0("results/02_10_generate_abs_exposure_df/", Sys.Date())
dir.create(dir_to_save, recursive = TRUE)

# Temperature dependent transmission suitability 
ggsave(temp_transmission_response_curve, filename = paste0(dir_to_save, "/temp_transmission_response_curve.png"), dpi = 300,  width = 7.5, height = 8) 
ggsave(temp_transmission_response_curve_cropped, filename = paste0(dir_to_save, "/temp_transmission_response_curve_cropped.png"), dpi = 300,  width = 7.5, height = 8) 

# Absolute exposures
write_csv(abs_exposures_df,
          paste0(dir_to_save, "/abs_exposures.csv"))

# Processed climate indices 
write_csv(gdd_by_season_month,
          paste0(dir_to_save, "/gdd_by_season_month.csv"))

write_csv(seasons_trans_suitability_by_month,
          paste0(dir_to_save, "/temperature_dependent_transmission_suitability_by_season_month.csv"))

write_csv(seasons_ppt_by_month,
          paste0(dir_to_save, "/ppt_by_season_month.csv"))

write_csv(climate_exposures_df,
          paste0(dir_to_save, "/season_month_climate_exposures.csv"))

write_csv(gdd_by_season_phase,
          paste0(dir_to_save, "/gdd_by_season_phase.csv"))

write_csv(seasons_trans_suitability_by_phase,
          paste0(dir_to_save, "/temperature_dependent_transmission_suitability_by_season_phase.csv"))

write_csv(seasons_ppt_by_phase,
          paste0(dir_to_save, "/ppt_by_season_phase.csv"))

write_csv(phase_climate_exposures_df,
          paste0(dir_to_save, "/season_phase_climate_exposures.csv"))

