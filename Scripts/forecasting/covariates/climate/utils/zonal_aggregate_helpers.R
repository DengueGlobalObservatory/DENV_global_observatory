#' ---
#' title: "zonal_aggregate_helpers"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Functions for 03_zonal_aggregate.R: country polygons, aligning the
#' population raster to the ERA5-Land grid, area-weighted and
#' population-weighted country means from a raster stack, and file-name /
#' incremental-run bookkeeping. No top-level script logic, so this can be
#' sourced by both the script and its tests.
#'
#' Design notes:
#' - Polygons come from rnaturalearth 10m *map units*, matched on `iso_a3_eh`.
#'   Map units (not sovereign countries) are needed for GDO's overseas
#'   territories (French Guiana, Guadeloupe, Martinique, Reunion) and were
#'   checked to cover all 83 enabled countries in `country-config.csv`.
#' - WorldPop is on a 0.1 degree grid whose cell edges sit on multiples of
#'   0.1; ERA5-Land's edges sit half a cell off (nodes at multiples of 0.1).
#'   `align_population()` therefore resamples population onto the ERA5 grid
#'   (via half-cell sub-division) so counts are conserved. exactextractr needs the
#'   weights raster on the same grid as the values.
#' - "Unweighted" (`_unwt`) is the polygon-coverage-weighted mean of cells
#'   (exactextractr "mean"), i.e. an area average, not a plain cell average.
#' - Fallbacks so no country is silently NA: (1) if population weights are all
#'   zero/NA in a polygon, the weighted value falls back to the unweighted one
#'   (`wt_fallback = TRUE`); (2) if every ERA5-Land cell touching a polygon is
#'   NA (ERA5-Land is land-only, so small islands can fall on sea cells), the
#'   raster is gap-filled from neighbours within 2 cells and re-extracted
#'   (`filled = TRUE`). Anything still NA is returned as NA and warned about.
#'
#' Timeline:
#' ========
#' 29-09-2026: Created. Stage 6 of
#'   planning/2026_forecast_evaluation/04_Climate_Covariate_Pipeline_Plan.md.

# ---- Polygons ---------------------------------------------------------------

#' Country polygons for every enabled country in the config.
#'
#' @param config_path Path to `country-config.csv` (needs `iso3`, `enabled`).
#' @return An `sf` object with one row per enabled `iso3`.
load_country_polygons <- function(config_path) {
  enabled_iso3 <- readr::read_csv(config_path, show_col_types = FALSE) %>%
    dplyr::filter(enabled) %>%
    dplyr::pull(iso3)

  old_s2 <- sf::sf_use_s2(FALSE)
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)

  polys <- rnaturalearth::ne_countries(scale = 10, type = "map_units", returnclass = "sf") %>%
    dplyr::filter(iso_a3_eh %in% enabled_iso3) %>%
    dplyr::transmute(iso3 = iso_a3_eh) %>%
    dplyr::group_by(iso3) %>%
    dplyr::summarise(.groups = "drop") %>%
    sf::st_make_valid()

  # ---- check ----
  missing_iso3 <- setdiff(enabled_iso3, polys$iso3)
  if (length(missing_iso3) > 0) {
    cli::cli_abort("No polygon found for enabled countries: {.val {missing_iso3}}.")
  }

  polys
}

# ---- Population alignment ---------------------------------------------------

#' Resample a population-count raster onto another raster's grid, conserving
#' counts.
#'
#' Assumes the two grids have the same resolution but are offset by half a
#' cell (WorldPop 0.1 degree vs ERA5-Land). Each source cell is split into
#' 2x2 sub-cells (count / 4 each); every sub-cell then falls wholly inside one
#' template cell, so the sum is exact - computed as 4 x the mean of the four
#' sub-cells. (terra's `resample(method = "sum")` was tried first and is
#' unreliable: +21% on a synthetic half-cell shift, and exactly double on the
#' real global raster. The mean-based version conserves the global total to
#' within a rounding error.)
#'
#' @param pop `SpatRaster` of persons per cell.
#' @param template `SpatRaster` whose grid (extent, resolution) to match.
#' @return Single-layer `SpatRaster` on the template grid; NA set to 0.
align_population <- function(pop, template) {
  pop[is.na(pop)] <- 0
  fine <- terra::disagg(pop, fact = 2) / 4
  # Pad with zeros out to the template's extent so every template cell has all
  # four sub-cells (otherwise edge cells would be averaged over fewer and
  # overcounted).
  fine <- terra::extend(fine, terra::ext(template))
  fine[is.na(fine)] <- 0
  aligned <- terra::resample(fine, template[[1]], method = "average") * 4
  aligned[is.na(aligned)] <- 0
  names(aligned) <- "pop"
  aligned
}

#' Read an ERA5-Land NetCDF, assigning lon/lat WGS84 if the file carries no CRS
#' (the CDS files read through GDAL lack one; the grid is regular lon/lat).
#'
#' @param file Path to a `.nc` file.
#' @return `SpatRaster`.
read_era5_raster <- function(file) {
  r <- terra::rast(file)
  if (terra::crs(r) == "") terra::crs(r) <- "EPSG:4326"
  r
}

# ---- Extraction -------------------------------------------------------------

#' Population-weighted and unweighted country means for every layer of a raster.
#'
#' @param r The climate raster: a `SpatRaster` of ERA5-Land values, one layer
#'   per day for a temperature statistic (mean, min or max) or a single layer
#'   for a month of precipitation. Layers in chronological order.
#' @param polys `sf` from [load_country_polygons()].
#' @param weights Single-layer `SpatRaster` on the same grid as `r`.
#' @return Tibble with `iso3`, `layer` (integer index into `r`), `value`
#'   (population-weighted), `value_unwt`, `wt_fallback`, `filled`.
extract_country_values <- function(r, polys, weights) {
  n_layers <- terra::nlyr(r)
  names(r) <- sprintf("L%03d", seq_len(n_layers))

  extract_once <- function(rast, p) {
    exactextractr::exact_extract(
      rast, p,
      fun = c("mean", "weighted_mean"), weights = weights,
      append_cols = "iso3", progress = FALSE
    ) %>%
      # exactextractr drops the layer suffix for single-layer input.
      dplyr::rename_with(~ if (n_layers == 1) paste0(.x, ".L001") else .x, dplyr::any_of(c("mean", "weighted_mean"))) %>%
      tidyr::pivot_longer(
        -iso3,
        names_to = c("stat", "layer"),
        names_pattern = "^(weighted_mean|mean)\\.L(\\d+)$"
      ) %>%
      dplyr::mutate(layer = as.integer(layer)) %>%
      tidyr::pivot_wider(names_from = stat, values_from = value) %>%
      dplyr::rename(value = weighted_mean, value_unwt = mean)
  }

  out <- extract_once(r, polys) %>%
    dplyr::mutate(
      dplyr::across(c(value, value_unwt), ~ ifelse(is.nan(.x), NA_real_, .x)),
      filled = FALSE
    )

  # Gap-fill pass for polygons whose cells are entirely NA in any layer.
  fill_iso3 <- unique(out$iso3[is.na(out$value_unwt)])
  if (length(fill_iso3) > 0) {
    r_filled <- terra::focal(r, w = 5, fun = "mean", na.policy = "only", na.rm = TRUE)
    names(r_filled) <- names(r)
    refit <- extract_once(r_filled, polys[polys$iso3 %in% fill_iso3, ]) %>%
      dplyr::transmute(
        iso3, layer,
        value_fill = ifelse(is.nan(value), NA_real_, value),
        value_unwt_fill = ifelse(is.nan(value_unwt), NA_real_, value_unwt)
      )

    out <- out %>%
      dplyr::left_join(refit, by = c("iso3", "layer")) %>%
      dplyr::mutate(
        filled = is.na(value_unwt) & !is.na(value_unwt_fill),
        value = dplyr::if_else(filled, value_fill, value),
        value_unwt = dplyr::if_else(filled, value_unwt_fill, value_unwt)
      ) %>%
      dplyr::select(-value_fill, -value_unwt_fill)
  }

  out %>%
    dplyr::mutate(
      wt_fallback = is.na(value) & !is.na(value_unwt),
      value = dplyr::coalesce(value, value_unwt)
    ) %>%
    dplyr::arrange(iso3, layer)
}

# ---- File-name and date bookkeeping ----------------------------------------

#' First-of-month date from a ERA5-Land cache file name.
#'
#' @param file File name (temp_<statistic>_YYYY_MM.nc or precip_YYYY_MM.nc).
#' @return Named list: `source` ("temp_<statistic>" or "precip"), `year_month`
#'   (`Date`). Aborts on an unrecognised name.
parse_era5_filename <- function(file) {
  file <- basename(file)
  m <- regmatches(file, regexec("^(temp_daily_[a-z]+|precip)_(\\d{4})_(\\d{2})\\.nc$", file))[[1]]

  # ---- check ----
  if (length(m) == 0) {
    cli::cli_abort("Unrecognised ERA5-Land file name {.file {file}}.")
  }

  list(source = m[2], year_month = as.Date(sprintf("%s-%s-01", m[3], m[4])))
}

#' Calendar dates for the layers of a daily-statistics file.
#'
#' Layers are assumed chronological, one per day of the month; aborts if the
#' layer count is not the month's length (a partial or malformed download).
#'
#' @param year_month `Date`, first of the month.
#' @param n_layers Integer.
#' @return `Date` vector of length `n_layers`.
layer_dates <- function(year_month, n_layers) {
  n_days <- lubridate::days_in_month(year_month)

  # ---- check ----
  if (n_layers != n_days) {
    cli::cli_abort("Expected {n_days} daily layers for {format(year_month, '%Y-%m')}, found {n_layers}.")
  }

  seq(year_month, by = "day", length.out = n_layers)
}

#' Which months need (re-)extracting on this run.
#'
#' A month is processed if it is in the trailing overwrite window (ERA5-Land
#' revises recent months), or any enabled country has no row for it yet (new
#' month, or a country added to the config).
#'
#' @param available_months `Date` vector of months with complete files on disk.
#' @param done Tibble with `year_month` and `iso3` already in the output.
#' @param enabled_iso3 Character vector of enabled countries.
#' @param overwrite_months Integer, size of the trailing window.
#' @return Sorted `Date` vector.
months_to_extract <- function(available_months, done, enabled_iso3, overwrite_months) {
  available_months <- sort(unique(available_months))
  if (length(available_months) == 0) return(available_months[0])

  complete <- done %>%
    dplyr::group_by(year_month) %>%
    dplyr::summarise(all_present = all(enabled_iso3 %in% iso3), .groups = "drop") %>%
    dplyr::filter(all_present) %>%
    dplyr::pull(year_month)

  overwrite_from <- lubridate::`%m-%`(max(available_months), months(overwrite_months - 1L))

  available_months[available_months >= overwrite_from | !(available_months %in% complete)]
}
