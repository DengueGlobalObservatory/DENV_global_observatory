#' ---
#' title: "01_02_download_climate_data"
#' author: "K Joshi"
#' 
#' ---
#' 
#' Overview: 
#' =========
#' 
#' Download daily temperature and precipitation data from https://cds.climate.copernicus.eu/datasets/derived-era5-single-levels-daily-statistics?tab=download between 1990 and 2025. 
#' 
#' Timeline:
#' =========
#' 17-02-2026: Initial commit.
#' 07-12-2026 (KMS): Raster bounds now come from the GDO's shared
#'   `request_area` (utils/era5land_download_helpers.R) instead of a bbox over
#'   the countries in 02_06_seasonal_alignment.R, so this download matches the
#'   ERA5-Land pipeline's extent. Added a check that the box covers every
#'   enabled country in pages/country/country-config.csv.
#' 07-12-2026 (KMS): Default `frequency` changed from "3_hourly" to
#'   "1_hourly". ERA5 reanalysis (HRES) accumulations are "over the hour ...
#'   ending at the validity date/time" (ECMWF ERA5 data documentation, Mean
#'   rates/fluxes and accumulations), so summing 3-hourly samples of
#'   total_precipitation adds 8 one-hour totals, not 24, understating daily
#'   rainfall by roughly a factor of 3. Temperature (instantaneous) also moves
#'   to hourly, which slightly improves the daily mean. Request size stays
#'   within the CDS limit.

library(reticulate)
library(tidyverse)
library(sf)

#--------------- Identify geographic bounds for raster data

# Single source of truth for the CDS extent, shared with 01_download_era5land.R
# and 01b_stream_era5land.R: [North, West, South, East], CDS convention.
# Full longitude range, so the Pacific Islands' antimeridian crossing needs no
# special handling.
source("Scripts/forecasting/covariates/climate/utils/era5land_download_helpers.R")
source("Scripts/forecasting/covariates/climate/utils/zonal_aggregate_helpers.R")

# ---- check ----
# Every enabled GDO country must fall inside the request box.
enabled_bbox <- load_country_polygons("pages/country/country-config.csv") %>%
  st_bbox()

box_covers_countries <- enabled_bbox[["ymax"]] <= request_area[1] &&
  enabled_bbox[["xmin"]] >= request_area[2] &&
  enabled_bbox[["ymin"]] >= request_area[3] &&
  enabled_bbox[["xmax"]] <= request_area[4]

if (!box_covers_countries) {
  cli::cli_abort(c(
    "{.var request_area} does not cover every enabled country.",
    "i" = "request_area (N, W, S, E): {request_area}",
    "i" = "Enabled-country extent (N, W, S, E): {round(enabled_bbox[c('ymax', 'xmin', 'ymin', 'xmax')], 2)}"
  ))
}

# ---- log ----
cli::cli_inform("CDS request area (N, W, S, E): {request_area}")


#--------------- Python setup
# install_python()
py_require(c("cdsapi"))

cdsapi <- import("cdsapi")

#--------------- Set up API for Climate Data Store
client <- cdsapi$Client()


#--------------- Download daily climate data
# Output directory
era5_dir <- "Assets/Dynamic/covars/era5_daily"
# subfolders
temp_mean_dir <- file.path(era5_dir, "daily_temperature_mean")
precip_dir <- file.path(era5_dir, "daily_precipitation")

# recursive = TRUE builds any missing parents (covars/ did not exist);
# showWarnings = FALSE so re-runs don't warn about existing folders.
for (d in c(temp_mean_dir, precip_dir)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# Download function
download_era5_daily <- function(client, variable, daily_statistic, years, output_dir, 
                                format = "netcdf",
                                time_zone = "utc+00:00",
                                # 1-hourly, not 3-hourly: ERA5 reanalysis
                                # precipitation is a 1-hour accumulation, so a
                                # daily_sum of 3-hourly samples covers only ~8
                                # of 24 hours (see Timeline 07-12-2026).
                                frequency = "1_hourly",
                                area = request_area){
  
  if (!dir.exists(output_dir)){
    stop("output_dir doesn't exist - make directory and try again")
  }
  
  for(yr in years){
    
    request <- list(
      product_type = "reanalysis",
      # the request format has been updated to request data_format
      data_format = format,
      variable = variable,
      year = as.character(yr),
      month = sprintf("%02d", 1:12),
      day = sprintf("%02d", 1:31),
      daily_statistic = daily_statistic,
      time_zone = time_zone,
      frequency = frequency,
      area = area
    )
    
    outfile <- file.path(
      output_dir,
      sprintf(
        "era5_%s_%s_%d.nc",
        paste(variable, collapse = "-"),
        daily_statistic,
        yr)
    )
    
    cat("Downloading", daily_statistic, "for", yr, "\n")
    
    client$retrieve(
      "derived-era5-single-levels-daily-statistics",
      request
    )$download(outfile)
    
  }
}

# set download years
dw_years <- 2017:2025

for( i in dw_years){

download_era5_daily(
     client = client,
     variable = "2m_temperature",
     daily_statistic = "daily_mean",
     years = 2022,
     output_dir = temp_mean_dir
   )
# Precipitation  
download_era5_daily(
  client = client,
  variable = "total_precipitation",
  daily_statistic = "daily_sum",
  years = i,
  output_dir = precip_dir
)
}