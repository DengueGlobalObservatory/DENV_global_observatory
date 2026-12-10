#!/usr/bin/env Rscript

#' ---
#' title: "00_climate_data_download_check"
#' author: "KM Susong"
#' ---
#'
#' Overview:
#' =========
#'
#' This is a short test the the file str and content of the climate covar base
#' dataframes.
#'
#' https://cds.climate.copernicus.eu/datasets/derived-era5-single-levels-daily-statistics?tab=download
#'
#' The test to pass are:
#'    1. File integrity
#'    2. dimensions (time and extent)
#'
#' Each .nc file under `covars_dir` is checked once and gets a single
#' pass/fail covering both tests.
#'
#' Input : Assets/Dynamic/covars/era5_daily/<variable folder>/era5_*_<year>.nc
#' Output: console report (one pass/fail line per file)
#'
#' Timeline:
#' ========
#' 08-12-2026: Created. Header and setup (config, expected values, file
#'   manifest); checks to follow.
#' 08-12-2026: Section 1, file integrity (opens, last layer readable,
#'   variable, units), recorded per file in `file_manifest`.

# ---- Set up ---------------------------------------
suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(stringr)
  library(lubridate)
  library(tibble)
  library(terra)
  library(cli)
})


## ---- Assets ---------------------------------------
# `request_area`: [North, West, South, East], as sent to CDS.
source("Scripts/forecasting/covariates/climate/utils/era5land_download_helpers.R")

## ---- Directory ---------------------------------------
covars_dir <- "Assets/Dynamic/covars/era5_daily"

## ---- Expected values ---------------------------------------
# One row per variable folder: the NetCDF variable and units it must contain.
expected_vars <- tibble::tribble(
  ~folder,                  ~varname, ~units,
  "daily_temperature_mean", "t2m",    "K",
  "daily_precipitation",    "tp",     "m"
)

## ---- Expected grid ---------------------------------------
# expected grid given the resolution and bounding box
expected_res <- 0.25  # ERA5 single-levels native grid, degrees

half_cell <- expected_res / 2

expected_grid <- list(
  nrow = (request_area[1] - request_area[3]) / expected_res + 1,
  ncol = 360 / expected_res,
  xmin = request_area[2] - half_cell,
  xmax = request_area[4] - half_cell,
  ymin = request_area[3] - half_cell,
  ymax = request_area[1] + half_cell
)

# ---- File reference ---------------------------------------
# Section builds a table with one row per downloaded file, 
# saying what each file should contain. This acts as a referance 
# to compare to what is in each actual file

# --check--:insure the expected files exist
if (!dir.exists(covars_dir)) {
  cli::cli_abort("Climate covariate folder not found: {.path {covars_dir}}.")
}

# list file paths
nc_paths <- list.files(covars_dir, pattern = "[.]nc$", recursive = TRUE, full.names = TRUE)

# --check--: insure files are present ar file path
if (length(nc_paths) == 0) {
  cli::cli_abort("No {.file .nc} files found under {.path {covars_dir}}.")
}

# build reference table for expected outcomes
file_manifest <- tibble::tibble(path = nc_paths) %>%
  dplyr::mutate(
    folder = basename(dirname(path)),
    file = basename(path),
    size_mb = file.size(path) / 1e6,
    # Download names files era5_<variable>_<statistic>_<year>.nc
    year = as.integer(stringr::str_match(file, "_(\\d{4})[.]nc$")[, 2]),
    expected_days = dplyr::if_else(lubridate::leap_year(year), 366L, 365L)
  ) %>%
  dplyr::left_join(expected_vars, by = "folder")

# --check--: is the reference table complete? 
bad_year <- file_manifest$file[is.na(file_manifest$year)]
if (length(bad_year) > 0) {
  cli::cli_abort("Cannot read a year from file name{?s}: {.file {bad_year}}.")
}

unknown_folder <- unique(file_manifest$folder[is.na(file_manifest$varname)])
if (length(unknown_folder) > 0) {
  cli::cli_abort(c(
    "No expected variable for folder{?s}: {.val {unknown_folder}}.",
    "i" = "Add {?it/them} to {.var expected_vars}."
  ))
}

# --log--: what is in the reference table?
cli::cli_h1("ERA5 download check")
cli::cli_inform("Folder: {.path {covars_dir}}")
cli::cli_inform(
  "Expected grid: {expected_grid$nrow} x {expected_grid$ncol} cells at {expected_res} deg; extent {expected_grid$xmin}, {expected_grid$xmax}, {expected_grid$ymin}, {expected_grid$ymax} (xmin, xmax, ymin, ymax)"
)
file_manifest %>%
  dplyr::group_by(folder) %>%
  dplyr::summarise(
    n_files = dplyr::n(),
    years = paste(range(year), collapse = "-"),
    total_gb = round(sum(size_mb) / 1e3, 2),
    .groups = "drop"
  ) %>%
  purrr::pwalk(function(folder, n_files, years, total_gb) {
    cli::cli_inform("{.val {folder}}: {n_files} file{?s}, {years}, {total_gb} GB")
  })


# ---- 1. file integrity ---------------------------------------
# checks include: (a) the file opens and is not truncated (b) it
# contains the expected variable (c) the units match

#' Check one ERA5 file opens, reads, and holds the expected variable and units.
#'
#' Problems are recorded, not raised, so one bad file does not stop the run.
#' terra reads only the header when opening a file, so a cut-off download can
#' still open; reading the values of the last layer, the part a truncated file
#' is missing, catches it.
#'
#' @param path Path to the `.nc` file.
#' @param varname Expected NetCDF variable name (e.g. `"tp"`).
#' @param units Expected units string (e.g. `"m"`).
#' @return One-row tibble: `integrity_pass` (lgl) and `integrity_issue` (chr,
#'   `NA` when the file passes, otherwise every problem found, `; `-separated).
check_file_integrity <- function(path, varname, units) {
  issues <- character()

  # --check--: (a) the file opens. A truncated NetCDF fails here (tested
  # 08-12-2026 on copies cut to 10% and 80%); GDAL's own warning is
  # suppressed, as the issue text below replaces it.
  r <- tryCatch(suppressWarnings(terra::rast(path)), error = function(e) e)
  if (inherits(r, "error")) {
    return(tibble::tibble(
      integrity_pass = FALSE,
      integrity_issue = "does not open as a NetCDF raster (truncated or corrupt)"
    ))
  }

  # --check--: (a) not truncated - the last layer's values can be read
  last_layer <- tryCatch(terra::values(r[[terra::nlyr(r)]]), error = function(e) e)
  if (inherits(last_layer, "error")) {
    issues <- c(issues, paste("last layer unreadable:", conditionMessage(last_layer)))
  }

  # --check--: (b) holds the expected variable, and only that one
  file_vars <- unique(terra::varnames(r))
  if (!identical(file_vars, varname)) {
    issues <- c(issues, paste0(
      "variable ", paste(file_vars, collapse = ", "), ", expected ", varname
    ))
  }

  # --check--: (c) units match
  file_units <- unique(terra::units(r))
  if (!identical(file_units, units)) {
    issues <- c(issues, paste0(
      "units ", paste(file_units, collapse = ", "), ", expected ", units
    ))
  }

  tibble::tibble(
    integrity_pass = length(issues) == 0,
    integrity_issue = if (length(issues) == 0) NA_character_ else paste(issues, collapse = "; ")
  )
}

# Run on every file; results are added to the reference table as columns, so
# section 2 adds its own and the final report reads both.
integrity_results <- file_manifest %>%
  dplyr::select(path, varname, units) %>%
  purrr::pmap(check_file_integrity) %>%
  purrr::list_rbind()

file_manifest <- dplyr::bind_cols(file_manifest, integrity_results)

# --log--: how many files passed integrity
cli::cli_h2("1. File integrity")
cli::cli_inform(
  "{sum(file_manifest$integrity_pass)} of {nrow(file_manifest)} file{?s} passed."
)


# ---- 2. Dimensions ---------------------------------------
# checks include: (a) layer count equals the days in the year
# and starts on 01-Jan and 31-Dec (b) resolution is correct
# (c) extent (/grid) is correct
