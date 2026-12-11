#' ---
#' title: "02_08_generate_at_risk_pop_raster"
#' author: "K Joshi"
#' 
#' ---
#' 
#' Overview: 
#' =========
#'
#' - Overlay binary risk raster from https://www.nature.com/articles/s41467-025-58609-5 on population raster. 
#' 
#' Timeline:
#' =========
#' 17-02-2026: Initial commit. 

library(rnaturalearth)
library(tidyverse)
library(countrycode)
library(sf)
library(terra)

#--------------- Overlay population and occurrence rasters

#----- Load functions 
source("scripts/functions/data_prep/00_generate_at_risk_pop_raster_functions.R")

#----- Load population and occurrence rasters

# GHSL Population raster 
pop_raster_2025 <- rast("data/ghs_pop_raster/GHS_POP_E2025_GLOBE_R2023A_4326_30ss_V1_0/GHS_POP_E2025_GLOBE_R2023A_4326_30ss_V1_0.tif")

# Binary occurrence raster 
# https://github.com/ahyoung-lim/Arbo_riskmaps_public/blob/main/outputs/Rasters/DCZ_binmap_mean.tif
denv_occurrence_raster <- rast("data/Arbo_riskmaps_public-main/outputs/Rasters/DCZ_binmap_mean.tif")

#----- Overlay occurrence raster on population raster  

# Align rasters 
at_risk_pop_raster_list <- list(
  "pop_raster" = pop_raster_2025, 
  "occurrence_raster" = denv_occurrence_raster
)
pop_occurrence_aligned_rasters <- align_pop_occ_raster(at_risk_pop_raster_list)

at_risk_denv_pop_raster <- overlay_pop_occ_rasters(pop_occurrence_aligned_rasters$pop_raster, 
                                                   pop_occurrence_aligned_rasters$occurrence_raster)

at_risk_denv_pop_raster <- overlay_pop_occ_rasters(
  pop_occurrence_aligned_rasters$pop_raster, 
  pop_occurrence_aligned_rasters$occurrence_raster
)

#----- Build an ERA5-grid template raster from one daily temperature layer
era5_template <- rast(
  list.files("data/era5_daily/daily_temperature_mean/", full.names = TRUE)[1],
  subds = "t2m"
)[[1]]

at_risk_denv_pop_era5 <- aggregate_at_risk_pop_to_template(
  at_risk_pop_raster = at_risk_denv_pop_raster,
  template_raster = era5_template
)

#--------------- Saving
# Save at risk pop weighted raster
writeRaster(at_risk_denv_pop_raster,
            "results/02_08_generate_at_risk_pop_raster/at_risk_denv_pop.tif", overwrite=TRUE)

writeRaster(at_risk_denv_pop_era5,
            "results/02_08_generate_at_risk_pop_raster/at_risk_denv_pop_era5.tif", overwrite=TRUE)

