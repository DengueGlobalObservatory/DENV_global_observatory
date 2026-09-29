#' ---
#' title: "population_download_helpers"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Pure functions for 02_download_population.R: mapping a calendar year to the
#' nearest downloaded WorldPop year, and downloading + aggregating that year's
#' global raster. No top-level script logic, so this can be sourced by both the
#' download script and its tests with no side effects.
#'
#' Source: WorldPop Global 2015-2030, R2025A v1, 1km, **constrained population
#' counts** (persons per cell, not density), one global GeoTIFF per year
#' (~289MB), openly downloadable with no login. Hub listing:
#' https://hub.worldpop.org/geodata/listing?id=137
#'
#' Decided 2026-09-29, replacing GPWv4: GPWv4 stops at 2020, only serves
#' density via geodata, and its count product needs an Earthdata login (HTTP
#' 401). WorldPop has an estimate for every year 2015-2030 and no login.
#'
#' Year strategy: to limit download volume, only every third year is
#' downloaded (`wp_years`: 2015, 2018, 2021, 2024). Every calendar year maps to
#' the nearest of those (`resolve_wp_year()`): everything before 2015 uses
#' 2015, and everything after 2024 uses 2024 (2025-2030 are WorldPop
#' projections, so are not used as anchors). Judged acceptable because
#' national population weights change slowly.
#'
#' Each raw 1km raster is summed up to 0.1 degrees (12x12 cells) straight after
#' download, then the raw file is deleted. 0.1 degrees is the ERA5-Land grid
#' resolution, so finer population detail would be averaged away anyway, and
#' the summed counts stay counts. The cached ~1MB-scale aggregated file is what
#' Stage 6 reads.
#'
#' Like the ERA5-Land downloads, this is one global raster per year, not per
#' country. No checkpoint file is needed: an aggregated year already in the
#' cache is skipped, and a new country needs no new download.
#'
#' Timeline:
#' ========
#' 29-09-2026: Created as a GPWv4 (geodata density) downloader.
#' 29-09-2026: Rewritten for WorldPop constrained 1km counts, every third year,
#'   aggregated to 0.1 degrees.

# ---- Config (edit freely) --------------------------------------------------

wp_years <- c(2015, 2018, 2021, 2024)

# 1km WorldPop cells are 30 arc-seconds (1/120 degree); 12 of them = 0.1 degrees.
wp_agg_factor <- 12L

wp_base_url <- "https://data.worldpop.org/GIS/Population/Global_2015_2030/R2025A"

# ---- Year mapping -----------------------------------------------------------

#' Map a calendar year to the nearest downloaded WorldPop year.
#'
#' Plain nearest-year rounding to `wp_years`; ties (none occur with 3-year
#' spacing at integer years) would go to the earlier year. Clamps years before
#' 2015 to 2015 and years after 2024 to 2024.
#'
#' @param calendar_year Numeric vector of years.
#' @return Numeric vector the same length as `calendar_year`, each value one of
#'   `wp_years`.
resolve_wp_year <- function(calendar_year) {
  # ---- check ----
  if (!is.numeric(calendar_year)) {
    cli::cli_abort("`calendar_year` must be numeric, not {.cls {class(calendar_year)}}.")
  }

  vapply(calendar_year, function(y) wp_years[which.min(abs(y - wp_years))], numeric(1))
}

# ---- Download -----------------------------------------------------------

#' Build the WorldPop URL and cache paths for one year.
#'
#' @param wp_year One of `wp_years`.
#' @param path Cache directory.
#' @return List with `url`, `raw_path` (temporary 1km download) and `agg_path`
#'   (cached 0.1 degree file).
wp_paths <- function(wp_year, path) {
  # ---- check ----
  if (!wp_year %in% wp_years) {
    cli::cli_abort("`wp_year` must be one of {.val {wp_years}}, not {.val {wp_year}}.")
  }

  file_name <- sprintf("global_pop_%s_CN_1km_R2025A_UA_v1.tif", wp_year)

  list(
    url = sprintf("%s/%s/0_Mosaicked/v1/1km_ua/constrained/%s", wp_base_url, wp_year, file_name),
    raw_path = file.path(path, file_name),
    agg_path = file.path(path, sprintf("worldpop_pop_%s_0p1deg.tif", wp_year))
  )
}

#' Sum a WorldPop raster up to a coarser grid.
#'
#' @param r A `SpatRaster` of population counts.
#' @param fact Integer aggregation factor (cells per side).
#' @return A `SpatRaster` of summed counts.
aggregate_population <- function(r, fact = wp_agg_factor) {
  terra::aggregate(r, fact = fact, fun = "sum", na.rm = TRUE)
}

#' Download (or reuse a cached copy of) one WorldPop year, aggregated to 0.1
#' degrees.
#'
#' @param wp_year One of `wp_years`.
#' @param path Directory to cache the aggregated raster in; the raw 1km file is
#'   deleted after aggregation.
#' @return A `SpatRaster` (persons per 0.1 degree cell, global extent).
download_wp_population <- function(wp_year, path) {
  p <- wp_paths(wp_year, path)

  if (!file.exists(p$agg_path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)

    httr2::request(p$url) %>%
      httr2::req_timeout(3600) %>%
      httr2::req_retry(max_tries = 3) %>%
      httr2::req_perform(path = p$raw_path)
    on.exit(unlink(p$raw_path), add = TRUE)

    agg <- aggregate_population(terra::rast(p$raw_path))

    # ---- check ----
    raw_total <- terra::global(terra::rast(p$raw_path), "sum", na.rm = TRUE)[[1]]
    agg_total <- terra::global(agg, "sum", na.rm = TRUE)[[1]]
    if (abs(agg_total / raw_total - 1) > 1e-6) {
      cli::cli_abort("Aggregation changed the global total for {wp_year}: {raw_total} -> {agg_total}.")
    }

    terra::writeRaster(agg, p$agg_path, overwrite = TRUE)
  }

  r <- terra::rast(p$agg_path)
  names(r) <- "population_count"
  r
}
