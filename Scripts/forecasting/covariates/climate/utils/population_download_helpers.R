#' ---
#' title: "population_download_helpers"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Pure functions for 02_download_population.R: mapping a calendar year to the
#' nearest available GPWv4 population year, and downloading that year's global
#' raster. No top-level script logic, so this can be sourced by both the
#' download script and its tests with no side effects.
#'
#' Source: GPWv4 (CIESIN/SEDAC) via `geodata::population()`, decided 2026-09-29
#' in place of WorldPop. WorldPop's Global2 (R2025A) release does cover
#' 2015-2030 - the year-range gap in the original plan is real and resolved -
#' but there's no practical per-country-year download path found for it (the
#' `geodata` package's own `population()` is GPWv4, not WorldPop; WorldPop's
#' raw file server bundles the entire release into one 5.2GB zip; the
#' interactive Hub's download links are JS-generated). GPWv4 is coarser
#' (arc-minutes, not ~100m) and stops at 2020, so any year is mapped to the
#' nearest of GPWv4's five available years (2000/2005/2010/2015/2020), with
#' every year from 2018 onward - including all of 2021-2026 and beyond -
#' falling back to the 2020 raster. Judged acceptable given climate covariates
#' are national and monthly; can be swapped for a true WorldPop pipeline later
#' without touching anything downstream, since Stage 6 only ever sees "a
#' population raster for year Y", not which source produced it.
#'
#' Confirmed by a live download, 2026-09-29: `geodata::population()` returns
#' GPWv4 **population density** (people/km^2 - the file is literally named
#' `gpw_v4_population_density_rev11_<year>_30s.tif`), not a raw population
#' count. Values range 0 to ~810,000 in spots, a known GPWv4 artifact at tiny
#' landmasses, not a real density. Summing this raster's raw values is
#' meaningless (confirmed: it does not come close to world population) -
#' `03_zonal_aggregate.R` MUST multiply by each cell's area (e.g.
#' `terra::cellSize()`) before using it as a population weight, not treat the
#' downloaded values as counts directly.
#'
#' Like the ERA5-Land downloads, this is one global raster per year, not per
#' country - `03_zonal_aggregate.R` extracts each country's values from it.
#' No checkpoint file is needed here (unlike 01_download_era5land.R): GPWv4's
#' five years are fixed and never grow, `geodata::population()` already skips
#' re-downloading a file already in `path`, and a new country needs no new
#' download at all, only a new Stage 6 extraction.
#'
#' Timeline:
#' ========
#' 29-09-2026: Created. Stage 5 of
#'   planning/2026_forecast_evaluation/04_Climate_Covariate_Pipeline_Plan.md.
#' 29-09-2026: Live-tested; confirmed the download is density, not count -
#'   flagged for Stage 6 (see above).

# ---- Config (edit freely) --------------------------------------------------

gpw_years <- c(2000, 2005, 2010, 2015, 2020)

# 0.5 arc-minutes is the finest resolution geodata::population() offers
# (~1km at the equator) - the best available approximation of WorldPop's
# ~100m, given the source change above.
default_gpw_res <- 0.5

# ---- Year mapping -----------------------------------------------------------

#' Map a calendar year to the nearest available GPWv4 year.
#'
#' Plain nearest-year rounding to `gpw_years`. Because 2020 is the last
#' available year, this naturally clamps every year from 2018 onward
#' (including all years after 2020, indefinitely) to 2020 - no separate
#' clamping logic is needed. Integer calendar years are never exactly
#' equidistant between two `gpw_years` (which are spaced 5 years apart, an
#' odd number), so there is no tie to break.
#'
#' @param calendar_year Numeric vector of years.
#' @return Numeric vector the same length as `calendar_year`, each value one
#'   of `gpw_years`.
resolve_gpw_year <- function(calendar_year) {
  # ---- check ----
  if (!is.numeric(calendar_year)) {
    cli::cli_abort("`calendar_year` must be numeric, not {.cls {class(calendar_year)}}.")
  }

  vapply(calendar_year, function(y) gpw_years[which.min(abs(y - gpw_years))], numeric(1))
}

# ---- Download -----------------------------------------------------------

#' Download (or reuse a cached copy of) one GPWv4 population year.
#'
#' @param gpw_year One of `gpw_years`.
#' @param path Directory to cache the raster in (passed through to
#'   `geodata::population()`, which skips re-downloading a file already there).
#' @param res Resolution in arc-minutes; one of 10, 5, 2.5, 0.5. Defaults to
#'   `default_gpw_res`, the finest available.
#' @return A `SpatRaster` (population count, global extent).
download_gpw_population <- function(gpw_year, path, res = default_gpw_res) {
  # ---- check ----
  if (!gpw_year %in% gpw_years) {
    cli::cli_abort("`gpw_year` must be one of {.val {gpw_years}}, not {.val {gpw_year}}.")
  }

  geodata::population(year = gpw_year, res = res, path = path)
}
