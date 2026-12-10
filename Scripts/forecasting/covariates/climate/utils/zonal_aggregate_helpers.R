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

#' Country polygons: every enabled country, or every Natural Earth country.
#'
#' All-countries mode exists for the streaming run, which deletes raw ERA5-Land
#' grids after extraction: extracting everything once means a country added to
#' the config later needs no re-download. Units without a usable ISO code
#' (`-99`/NA, e.g. Kosovo) are dropped; units sharing a code are unioned.
#'
#' @param config_path Path to `country-config.csv` (needs `iso3`, `enabled`).
#' @param all_countries If `TRUE`, return every Natural Earth map unit with an
#'   ISO code; the enabled countries are still checked to be present.
#' @return An `sf` object with one row per `iso3`.
load_country_polygons <- function(config_path, all_countries = FALSE) {
  enabled_iso3 <- readr::read_csv(config_path, show_col_types = FALSE) %>%
    dplyr::filter(enabled) %>%
    dplyr::pull(iso3)

  old_s2 <- sf::sf_use_s2(FALSE)
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)

  units <- rnaturalearth::ne_countries(scale = 10, type = "map_units", returnclass = "sf") %>%
    dplyr::filter(!is.na(iso_a3_eh), iso_a3_eh != "-99")

  if (!all_countries) {
    units <- dplyr::filter(units, iso_a3_eh %in% enabled_iso3)
  }

  polys <- units %>%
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

  extract_once <- function(rast, p, wts = weights) {
    exactextractr::exact_extract(
      rast, p,
      fun = c("mean", "weighted_mean"), weights = wts,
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

  # Gap-fill pass for polygons whose cells are entirely NA in any layer. Done
  # per country on a small crop: terra::focal() segfaulted on the full global
  # 30-layer stack (found on the first real ERA5 grid, 2026-09-29).
  fill_iso3 <- unique(out$iso3[is.na(out$value_unwt)])
  if (length(fill_iso3) > 0) {
    refit <- purrr::map(fill_iso3, function(iso) {
      p <- polys[polys$iso3 == iso, ]
      bb <- sf::st_bbox(p)
      pad <- 3 * terra::res(r)  # focal window is 5 cells, so keep a margin of 3
      box <- terra::ext(bb[["xmin"]] - pad[1], bb[["xmax"]] + pad[1], bb[["ymin"]] - pad[2], bb[["ymax"]] + pad[2])
      if (is.null(terra::intersect(box, terra::ext(r)))) return(NULL)
      rc <- terra::crop(r, box)
      wc <- terra::crop(weights, box)
      rf <- terra::focal(rc, w = 5, fun = "mean", na.policy = "only", na.rm = TRUE)
      names(rf) <- names(rc)
      extract_once(rf, p, wc)
    }) %>%
      dplyr::bind_rows(tibble::tibble(iso3 = character(), layer = integer(), value = double(), value_unwt = double())) %>%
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

# ---- Month-level extraction and per-month tables ----------------------------

#' Daily temperature for one month, all three statistics, one row per country
#' and day.
#'
#' @param year_month `Date`, first of the month.
#' @param files Named character vector of the three file paths, names being the
#'   output columns: `c(temp_mean = ..., temp_min = ..., temp_max = ...)`.
#' @param polys `sf` from [load_country_polygons()].
#' @param weights Population `SpatRaster` on the ERA5 grid ([align_population()]).
#' @param layers Optional integer vector: layers to use from each file (when the
#'   files hold more than this month, e.g. a year chunk). `NULL` uses all.
#' @return Tibble: `iso3`, `date`, the three columns and their `_unwt` versions,
#'   `wt_fallback`, `filled`. Values are Kelvin.
extract_temperature_month <- function(year_month, files, polys, weights, layers = NULL) {
  purrr::imap(files, function(file, variable) {
    r <- read_era5_raster(file)
    if (!is.null(layers)) r <- r[[layers]]
    dates <- layer_dates(year_month, terra::nlyr(r))

    extract_country_values(r, polys, weights) %>%
      dplyr::mutate(date = dates[layer], variable = variable) %>%
      dplyr::select(iso3, date, variable, value, value_unwt, wt_fallback, filled)
  }) %>%
    dplyr::bind_rows() %>%
    dplyr::group_by(iso3, date) %>%
    dplyr::summarise(
      temp_mean = value[variable == "temp_mean"],
      temp_min = value[variable == "temp_min"],
      temp_max = value[variable == "temp_max"],
      temp_mean_unwt = value_unwt[variable == "temp_mean"],
      temp_min_unwt = value_unwt[variable == "temp_min"],
      temp_max_unwt = value_unwt[variable == "temp_max"],
      wt_fallback = any(wt_fallback),
      filled = any(filled),
      .groups = "drop"
    )
}

#' Monthly precipitation for one month, one row per country.
#'
#' @inheritParams extract_temperature_month
#' @param file Path to the precipitation `.nc`.
#' @param layer Optional single layer index (when the file holds several months).
#' @return Tibble: `iso3`, `year_month`, `precip_rate_m` (mean daily rate in
#'   metres), `precip_rate_m_unwt`, `wt_fallback`, `filled`.
extract_precip_month <- function(year_month, file, polys, weights, layer = NULL) {
  r <- read_era5_raster(file)
  if (!is.null(layer)) r <- r[[layer]]

  extract_country_values(r, polys, weights) %>%
    dplyr::transmute(
      iso3, year_month = year_month,
      precip_rate_m = value, precip_rate_m_unwt = value_unwt,
      wt_fallback, filled
    )
}

#' Path of one month's country table.
#'
#' Tables are stored one small CSV per month (not one big file), so re-running
#' a month simply overwrites its file and nothing needs read-modify-write.
#'
#' @param tables_dir Root directory of the country tables.
#' @param kind `"temperature"` or `"precip"`.
#' @param year_month `Date`.
month_table_path <- function(tables_dir, kind, year_month) {
  file.path(tables_dir, kind, sprintf("%s_%s.csv", kind, format(year_month, "%Y_%m")))
}

#' Months and countries already present in one kind's per-month tables.
#'
#' @inheritParams month_table_path
#' @return Tibble with `year_month` (`Date`) and `iso3`; empty if none exist.
read_done_months <- function(tables_dir, kind) {
  files <- list.files(file.path(tables_dir, kind), pattern = "\\.csv$", full.names = TRUE)
  empty <- tibble::tibble(year_month = as.Date(character()), iso3 = character())
  if (length(files) == 0) return(empty)

  purrr::map(files, function(f) {
    m <- regmatches(basename(f), regexec("_(\\d{4})_(\\d{2})\\.csv$", basename(f)))[[1]]
    iso3 <- readr::read_csv(f, col_select = "iso3", show_col_types = FALSE, col_types = readr::cols(iso3 = "c"))$iso3
    tibble::tibble(year_month = as.Date(sprintf("%s-%s-01", m[2], m[3])), iso3 = unique(iso3))
  }) %>%
    dplyr::bind_rows()
}

#' Write one month's table, creating the directory as needed.
#'
#' @param df Tibble from [extract_temperature_month()] / [extract_precip_month()].
#' @param path From [month_table_path()].
write_month_table <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(df, path)
  invisible(path)
}

#' Paths of the four ERA5-Land files for one month (naming set by
#' 01_download_era5land.R / the streaming driver).
#'
#' @param era5_dir Directory holding the raw `.nc` files.
#' @param year_month `Date`.
#' @return List: `temp` (named vector `temp_mean`/`temp_min`/`temp_max`) and `precip`.
era5_month_files <- function(era5_dir, year_month) {
  ym <- format(year_month, "%Y_%m")
  list(
    temp = c(
      temp_mean = file.path(era5_dir, sprintf("temp_daily_mean_%s.nc", ym)),
      temp_min = file.path(era5_dir, sprintf("temp_daily_minimum_%s.nc", ym)),
      temp_max = file.path(era5_dir, sprintf("temp_daily_maximum_%s.nc", ym))
    ),
    precip = file.path(era5_dir, sprintf("precip_%s.nc", ym))
  )
}

#' Extract one month from raw files already on disk and write its tables.
#'
#' @param year_month `Date`.
#' @param era5_dir Directory holding the raw `.nc` files.
#' @param polys `sf` from [load_country_polygons()].
#' @param weights Population `SpatRaster` on the ERA5 grid.
#' @param tables_dir Root directory of the country tables.
#' @param kinds Any of `"temperature"`, `"precip"`.
#' @return Character vector of table paths written, invisibly.
process_month <- function(year_month, era5_dir, polys, weights, tables_dir, kinds = c("temperature", "precip")) {
  files <- era5_month_files(era5_dir, year_month)
  written <- character()

  if ("temperature" %in% kinds) {
    path <- month_table_path(tables_dir, "temperature", year_month)
    write_month_table(extract_temperature_month(year_month, files$temp, polys, weights), path)
    written <- c(written, path)
  }
  if ("precip" %in% kinds) {
    path <- month_table_path(tables_dir, "precip", year_month)
    write_month_table(extract_precip_month(year_month, files$precip, polys, weights), path)
    written <- c(written, path)
  }

  invisible(written)
}

#' Extract every month of a year chunk from its raw files and write the tables.
#'
#' @param kind `"temperature"` (needs the three `temp_daily_*` chunk files) or
#'   `"precip"` (needs the `precip` chunk file).
#' @param raw_dir Directory holding the raw chunk files.
#' @param year,m1,m2 The chunk (see `chunk_file()`).
#' @param months Optional `Date` vector restricting which months of the chunk
#'   are written (default: all of them).
#' @param get_weights Function taking a `Date` and returning the population
#'   raster on the ERA5 grid.
#' @inheritParams process_month
#' @return Character vector of table paths written, invisibly.
process_chunk <- function(kind, raw_dir, year, m1, m2, polys, get_weights, tables_dir, months = NULL) {
  all_months <- chunk_months(year, m1, m2)
  months <- if (is.null(months)) all_months else intersect(as.character(months), as.character(all_months)) %>% as.Date()
  written <- character()

  # CDS returns only the layers that exist, so a chunk requested a little
  # ahead of ERA5-Land's release can be shorter than planned; skip those months
  # rather than failing the whole chunk (they stay "todo" for the next run).
  first_file <- file.path(raw_dir, chunk_file(if (kind == "temperature") "temp_daily_mean" else "precip", year, m1, m2))
  n_layers <- terra::nlyr(terra::rast(first_file))

  for (ym in months) {
    ym <- as.Date(ym, origin = "1970-01-01")
    if (max(chunk_layer_index(ym, year, m1, daily = (kind == "temperature"))) > n_layers) {
      message("  skipping ", format(ym, "%Y-%m"), ": not in the downloaded file yet (", n_layers, " layers)")
      next
    }
    weights <- get_weights(ym)
    path <- month_table_path(tables_dir, kind, ym)

    if (kind == "temperature") {
      files <- c(
        temp_mean = file.path(raw_dir, chunk_file("temp_daily_mean", year, m1, m2)),
        temp_min = file.path(raw_dir, chunk_file("temp_daily_minimum", year, m1, m2)),
        temp_max = file.path(raw_dir, chunk_file("temp_daily_maximum", year, m1, m2))
      )
      df <- extract_temperature_month(ym, files, polys, weights, layers = chunk_layer_index(ym, year, m1, daily = TRUE))
    } else {
      file <- file.path(raw_dir, chunk_file("precip", year, m1, m2))
      df <- extract_precip_month(ym, file, polys, weights, layer = chunk_layer_index(ym, year, m1, daily = FALSE))
    }

    write_month_table(df, path)
    written <- c(written, path)
  }

  invisible(written)
}
