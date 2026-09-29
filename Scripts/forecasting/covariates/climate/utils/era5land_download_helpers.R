#' ---
#' title: "era5land_download_helpers"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Pure functions and config constants for 01_download_era5land.R: date-range
#' resolution, checkpoint read/write, and CDS request builders. No library()
#' calls beyond what's needed for the function bodies (dplyr, lubridate,
#' readr, ecmwfr, cli), no top-level script logic, so this can be sourced by
#' both the download script and its tests with no side effects. See
#' 01_download_era5land.R's header for the full design rationale (global-extent
#' grids, not per-country; the precipitation dataset scope change).
#'
#' Timeline:
#' ========
#' 28-09-2026: Created. Split out of 01_download_era5land.R so its functions
#'   are testable without running the script's download loop.

# ---- Config (edit freely) --------------------------------------------------

# All latitudes spanning any GDO country; full longitude range, so there is no
# antimeridian handling to get right (unlike a Pacific-Islands-only box would
# need). [North, West, South, East], CDS convention.
request_area <- c(75, -180, -60, 180)

temp_dataset <- "derived-era5-land-daily-statistics"
temp_statistics <- c(daily_mean = "temp_mean", daily_minimum = "temp_min", daily_maximum = "temp_max")

precip_dataset <- "reanalysis-era5-land-monthly-means"

trailing_overwrite_months <- 3L
default_backfill_years <- 15L

# ---- Date range -------------------------------------------------------------

#' First-of-month dates spanning `date_start` to `date_end`, inclusive.
#'
#' @param date_start,date_end `Date`. `date_start` must not be after `date_end`.
#' @return `Date` vector, ascending, each the first day of a month.
month_sequence <- function(date_start, date_end) {
  # ---- check ----
  if (date_start > date_end) {
    cli::cli_abort("`date_start` ({date_start}) must not be after `date_end` ({date_end}).")
  }

  seq(lubridate::floor_date(date_start, "month"), lubridate::floor_date(date_end, "month"), by = "month")
}

# ---- Checkpoint -------------------------------------------------------------

#' Read the download checkpoint, or an empty one if it doesn't exist yet.
#'
#' @param path Checkpoint CSV path.
#' @return Tibble: `source` (chr), `year_month` (Date, first-of-month),
#'   `downloaded_at` (POSIXct).
read_checkpoint <- function(path) {
  # ---- check ----
  if (!file.exists(path)) {
    return(tibble::tibble(
      source = character(0),
      year_month = as.Date(character(0)),
      downloaded_at = as.POSIXct(character(0))
    ))
  }

  readr::read_csv(path, show_col_types = FALSE) %>%
    dplyr::mutate(year_month = as.Date(year_month), downloaded_at = as.POSIXct(downloaded_at))
}

#' Record one (source, year_month) as downloaded, replacing any prior record
#' for that pair - this is how the trailing-months overwrite behaviour is
#' reflected in the checkpoint, not just on disk.
#'
#' @param checkpoint Tibble from [read_checkpoint()].
#' @param source,year_month The pair to record.
#' @return Updated checkpoint tibble (not written to disk).
record_checkpoint <- function(checkpoint, source, year_month) {
  checkpoint %>%
    dplyr::filter(!(source == !!source & year_month == !!year_month)) %>%
    dplyr::bind_rows(tibble::tibble(source = source, year_month = year_month, downloaded_at = Sys.time()))
}

#' Months to (re)download for one source: anything after the checkpoint's
#' latest month, plus the trailing overwrite window, intersected with the
#' requested range.
#'
#' @param all_months `Date` vector from [month_sequence()].
#' @param checkpoint Tibble from [read_checkpoint()].
#' @param source_name Which source's checkpoint rows to consult.
#' @return `Date` vector, a subset of `all_months`.
months_to_process <- function(all_months, checkpoint, source_name) {
  done <- checkpoint %>% dplyr::filter(source == source_name) %>% dplyr::pull(year_month)

  if (length(done) == 0) {
    return(all_months)
  }

  latest_done <- max(done)
  # Both operands are always the 1st of a month here, so there is no
  # day-doesn't-exist edge case to worry about (e.g. no Jan 31 - 1 month).
  overwrite_from <- lubridate::`%m-%`(latest_done, months(trailing_overwrite_months - 1L))

  all_months[all_months >= overwrite_from | !(all_months %in% done)]
}

# ---- Request builders --------------------------------------------------------

#' Build one `derived-era5-land-daily-statistics` request for a full month.
#'
#' @param year_month `Date`, first day of the target month.
#' @param statistic One of `names(temp_statistics)`, e.g. `"daily_mean"`.
#' @param target Output filename (written under the download script's `out_dir`).
#' @return Named list, the `request` argument for [ecmwfr::wf_request()].
build_temp_request <- function(year_month, statistic, target) {
  n_days <- lubridate::days_in_month(year_month)

  list(
    dataset_short_name = temp_dataset,
    variable = "2m_temperature",
    year = format(year_month, "%Y"),
    month = format(year_month, "%m"),
    day = sprintf("%02d", seq_len(n_days)),
    daily_statistic = statistic,
    time_zone = "utc+00:00",
    frequency = "1_hourly",
    area = request_area,
    data_format = "netcdf",
    target = target
  )
}

#' Build one `reanalysis-era5-land-monthly-means` request for one month.
#'
#' @inheritParams build_temp_request
#' @return Named list, the `request` argument for [ecmwfr::wf_request()].
build_precip_request <- function(year_month, target) {
  list(
    dataset_short_name = precip_dataset,
    variable = "total_precipitation",
    product_type = "monthly_averaged_reanalysis",
    year = format(year_month, "%Y"),
    month = format(year_month, "%m"),
    time = "00:00",
    area = request_area,
    data_format = "netcdf",
    target = target
  )
}

# ---- Download ----------------------------------------------------------------

#' Stage one request, skipping cleanly if it's already on disk (idempotent
#' re-runs - a month whose file already exists from a prior crashed run isn't
#' re-downloaded just because the checkpoint didn't get written).
#'
#' `reanalysis-era5-land-monthly-means` delivers a `.zip` (containing one
#' `.nc`) regardless of the requested `data_format` - confirmed by a live
#' download, 2026-09-28. This unwraps it so every file on disk ends up at its
#' plain `request$target` `.nc` path, and downstream code (Stage 6 on) never
#' needs to know the quirk exists.
#'
#' @param request Request list from a `build_*_request()` function.
#' @param out_dir Directory the file is downloaded into.
#' @return `TRUE` on success, `FALSE` on failure (logged, not aborted - one
#'   bad month should not stop the whole backfill).
download_one_month <- function(request, out_dir) {
  dest <- file.path(out_dir, request$target)

  if (file.exists(dest)) {
    cli::cli_inform("{.path {request$target}} already on disk, skipping download.")
    return(TRUE)
  }

  result <- tryCatch(
    ecmwfr::wf_request(request = request, transfer = TRUE, path = out_dir, verbose = FALSE),
    error = function(e) e
  )

  # ---- check ----
  if (inherits(result, "error")) {
    cli::cli_warn(c(
      "Download failed for {.path {request$target}}:",
      "x" = conditionMessage(result)
    ))
    return(FALSE)
  }

  if (!file.exists(dest) && file.exists(paste0(tools::file_path_sans_ext(dest), ".zip"))) {
    unwrap_zip_download(dest)
  }

  # ---- check ----
  if (!file.exists(dest)) {
    cli::cli_warn("wf_request() reported success for {.path {request$target}} but the expected file is missing.")
    return(FALSE)
  }

  TRUE
}

#' Unwrap a single-file `.zip` delivered in place of the requested `.nc`
#' (see [download_one_month()]) into that plain `.nc` path, then remove the zip.
#'
#' @param dest The plain `.nc` path that should exist afterwards.
#' @return `TRUE`, invisibly. Aborts if the zip doesn't contain exactly one file.
unwrap_zip_download <- function(dest) {
  zip_path <- paste0(tools::file_path_sans_ext(dest), ".zip")
  contents <- utils::unzip(zip_path, list = TRUE)

  # ---- check ----
  if (nrow(contents) != 1) {
    cli::cli_abort(c(
      "Expected exactly one file inside {.path {zip_path}}, found {nrow(contents)}.",
      "i" = "This dataset's zip-wrapping was only ever observed with one file - inspect it by hand."
    ))
  }

  utils::unzip(zip_path, files = contents$Name, exdir = dirname(dest))
  file.rename(file.path(dirname(dest), contents$Name), dest)
  file.remove(zip_path)

  invisible(TRUE)
}
