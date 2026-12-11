#' ---
#' title: "02_09_extract_climate_data"
#' author: "K Joshi"
#' 
#' ---
#' 
#' Overview: 
#' =========
#'
#' Process daily climate data 
#'    - Load climate rasters 
#'    - Overlay at-risk population rasters from https://www.nature.com/articles/s41467-025-58609-5.
#'    - Overlay location shape vectors and aggregate cells, weighted by at-risk population.
#' 
#' Timeline:
#' =========
#' 17-02-2026: Initial commit. 

library(rnaturalearth)
library(tidyverse)
library(countrycode)
library(geobr)
library(ncdf4)
library(sf)
library(terra)
library(exactextractr)
library(purrr)
library(future)
library(furrr)
library(lubridate)

plan(multisession, workers = 3)


#--------------- Load data and functions

#----- Functions 
source("scripts/functions/00_next_numbered_run_dir.R")
source("scripts/functions/00_load_most_recent_file.R")
source("scripts/functions/00_most_recent_run_dir.R")
source("scripts/functions/data_prep/00_extract_climate_data_functions.R")

#----- Season aligned data 
seasonal_alignment <- new.env()
source("scripts/02_06_seasonal_alignment.R",
       local = seasonal_alignment)

all_seasons <- seasonal_alignment$season_aligned_spatial_exclusion

national_seasons <- all_seasons$National
adm1_seasons <- all_seasons$ADM1
brazil_seasons <- all_seasons$Brazil

#---------------  Load shapefiles for climate data extraction

# National
target_countries_iso3 <- unique(national_seasons$iso3)
country_shapes <- ne_countries(scale = 50, type = "map_units") %>%
  dplyr::select(iso_a3_eh, geometry) %>%
  rename(iso3 = iso_a3_eh) %>%
  dplyr::filter(iso3 %in% target_countries_iso3)

# ADM1
target_adm1_countries_iso3 <- c(unique(adm1_seasons$iso3), "LAO", "DOM")
target_adm1_countries_iso2 <- countrycode(unique(target_adm1_countries_iso3), "iso3c", "iso2c")
not_at_risk <- c("AU-ACT", "AU-NSW", "AU-NT", "AU-SA", "AU-TAS", "AU-X02~", "AU-VIC", "AU-TAS", "AU-X03~", "AU-NSW", "AU-X04~", "AU-WA")

adm1_shapes <- ne_states(iso_a2 = target_adm1_countries_iso2) %>%
  dplyr::select(iso_3166_2, iso_a2, name, geometry) %>%
  rename(rne_iso_code = iso_3166_2) %>%
  group_by(rne_iso_code) %>%
  summarise(geometry = st_union(geometry), 
            .groups = "drop") %>%
  st_as_sf() %>%
  dplyr::filter(!rne_iso_code %in% not_at_risk) 

# Brazil mesoregions
meso_shapes <- read_meso_region(year = 2013, code_meso = "all", output = "sf") %>%
  dplyr::select(code_meso, geometry) %>%
  rename(mesoregion_number = code_meso)

# Combine shapefiles 
all_shapes_df <- list(country_shapes, adm1_shapes, meso_shapes) %>%
  lapply(function(df){
    df %>% st_as_sf() %>% 
      st_transform(crs = crs(country_shapes))
  }) %>%
  bind_rows() %>%
  group_by(iso3, rne_iso_code, mesoregion_number) %>% 
  mutate(location_id = cur_group_id())

#----- Identify years of data available by location
location_id_lookup <- all_shapes_df %>% 
  st_drop_geometry() %>%
  select(iso3, rne_iso_code, mesoregion_number, location_id) %>% 
  distinct() 

location_id_lookup_clean <- location_id_lookup %>% 
  mutate(iso3 = case_when(is.na(iso3) & !is.na(rne_iso_code) ~ countrycode(substr(rne_iso_code, 1, 2), "iso2c", "iso3c"),
                          is.na(iso3) & !is.na(mesoregion_number) ~ "BRA",
                          TRUE ~ iso3))

location_groups <- all_shapes_df %>%
  group_by(location_id) %>%
  group_split()

# Summarise each group in parallel
location_years <- future_map_dfr(location_groups, function(g) {
  g %>%
    mutate(
      geometry = st_union(geometry)
      )
},
.progress = TRUE)

#--------------- Extract daily climate data

#----- Load daily climate data raster filepaths 
daily_mean_temp_raster_filepaths <- list.files("data/era5_daily/daily_temperature_mean/", full.names = TRUE)
daily_tot_precip_raster_filepaths <- list.files("data/era5_daily/daily_precipitation/", full.names = TRUE)

#----- Extract data
pop_raster_path <- "results/02_08_generate_at_risk_pop_raster/at_risk_denv_pop_era5.tif"

daily_mean_temp_proc <- run_extraction_parallel(
  locations_sf         = location_years,
  climate_filepaths    = daily_mean_temp_raster_filepaths,
  climate_subds        = "t2m",
  pop_raster_path      = pop_raster_path,
  climate_variable_name = "mean_temp"
) 
# 2m temperature recorded in Kelvin

daily_total_precipitation_proc <- run_extraction_parallel(
  locations_sf         = location_years,
  climate_filepaths    = daily_tot_precip_raster_filepaths,
  climate_subds        = "tp",
  pop_raster_path      = pop_raster_path,
  climate_variable_name = "mean_precipitation"
)
# Precipitation reported in metres.

#----- Add location information to IDs

daily_mean_temp_proc_fin <- daily_mean_temp_proc %>% 
  left_join(location_id_lookup_clean, by = "location_id") %>% 
  mutate(mean_temp_celsius = mean_temp -  273.15) %>%
  dplyr::select(-location_id, -mean_temp)

daily_total_precipitation_proc_fin <- daily_total_precipitation_proc %>% 
  left_join(location_id_lookup_clean, by = "location_id") %>%
  mutate(mean_precipitation_mm = mean_precipitation * 1000) %>%
  dplyr::select(-location_id, -mean_precipitation)

monthly_temp_proc_fin <- monthly_temp_proc %>% 
  left_join(location_id_lookup_clean, by = "location_id") %>% 
  mutate(mean_temp_celsius = mean_temp -  273.15) %>%
  dplyr::select(-location_id, -mean_temp)

monthly_precip_proc_fin <- monthly_precip_proc %>% 
  left_join(location_id_lookup_clean, by = "location_id") %>%
  mutate(mean_precipitation_mm = mean_precipitation * 1000) %>%
  dplyr::select(-location_id, -mean_precipitation)

#--------------- Saving 
dir_to_save <- paste0("results/02_09_extract_climate_data/", Sys.Date())
dir.create(dir_to_save, recursive = TRUE)

# Daily temperature 
write_csv(daily_mean_temp_proc_fin,
          paste0(dir_to_save, "/daily_temp.csv"))

# Daily precipitation 
write_csv(daily_total_precipitation_proc_fin,
          paste0(dir_to_save, "/daily_precipitation.csv"))

# Monthly temperature 
write_csv(monthly_temp_proc_fin,
          paste0(dir_to_save, "/monthly_temp.csv"))

# Monthly precipitation 
write_csv(monthly_precip_proc_fin,
          paste0(dir_to_save, "/monthly_precipitation.csv"))

