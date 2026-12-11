#' ---
#' title: "cds_chunk_helpers"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Functions for 01b_stream_era5land.R, the year-chunk ERA5-Land downloader.
#' Talks to the CDS API directly (httr2) so jobs can be submitted without
#' waiting, tracked in a registry file, and picked up again after a restart -
#' the earlier wf_request() version lost jobs on timeout and, with four
#' requests per month, hit CDS's per-dataset queued-request cap (HTTP 400
#' "Number queued requests for this dataset exceeded", 2026-10-03).
#'
#' What was measured (2026-10-03, global, 2m temperature daily mean):
#' one 12-month request returns a 1.29GB file with one layer per day in
#' chronological order; ~78 min of CDS compute, but 3-8 h waiting in the queue,
#' hence few large requests, a small in-flight cap, and a persistent registry.
#'
#' A "chunk" is one year (or the part of it still needing work): contiguous
#' months `m1`..`m2` of one `year`. Raw file names carry all three, e.g.
#' `temp_daily_mean_2012_01-12.nc`, so a partial current year never collides
#' with a full one. Pure logic is separated from the network calls so it can
#' be unit tested.
#'
#' Timeline:
#' ========
#' 03-10-2026: Created.

# ---- Chunk planning ---------------------------------------------------------

#' Group months needing work into per-year contiguous chunks.
#'
#' @param todo_months `Date` vector, first of month.
#' @return Tibble: `year`, `m1`, `m2` (month numbers), newest year first. The
#'   chunk spans the earliest to latest todo month of that year, so months in
#'   between that were already done are simply re-extracted.
plan_chunks <- function(todo_months) {
  if (length(todo_months) == 0) {
    return(tibble::tibble(year = integer(), m1 = integer(), m2 = integer()))
  }

  tibble::tibble(year = lubridate::year(todo_months), month = lubridate::month(todo_months)) %>%
    dplyr::group_by(year) %>%
    dplyr::summarise(m1 = min(month), m2 = max(month), .groups = "drop") %>%
    dplyr::arrange(dplyr::desc(year))
}

#' First-of-month dates covered by a chunk.
chunk_months <- function(year, m1, m2) {
  seq(as.Date(sprintf("%d-%02d-01", year, m1)), by = "month", length.out = m2 - m1 + 1)
}

#' Raw file name of one source's chunk, e.g. `temp_daily_mean_2012_01-12.nc`.
#'
#' @param source `temp_daily_mean`, `temp_daily_minimum`, `temp_daily_maximum`
#'   or `precip`.
chunk_file <- function(source, year, m1, m2) {
  sprintf("%s_%d_%02d-%02d.nc", source, year, m1, m2)
}

#' Inverse of [chunk_file()].
#'
#' @return List: `source`, `year`, `m1`, `m2`. Aborts on an unrecognised name.
parse_chunk_filename <- function(file) {
  file <- basename(file)
  m <- regmatches(file, regexec("^(temp_daily_[a-z]+|precip)_(\\d{4})_(\\d{2})-(\\d{2})\\.nc$", file))[[1]]

  # ---- check ----
  if (length(m) == 0) {
    cli::cli_abort("Unrecognised chunk file name {.file {file}}.")
  }

  list(source = m[2], year = as.integer(m[3]), m1 = as.integer(m[4]), m2 = as.integer(m[5]))
}

#' Layer positions of one month inside its chunk file.
#'
#' Daily files have one layer per day from the 1st of `m1`; the precipitation
#' file has one layer per month.
#'
#' @param year_month `Date`, first of the month (must lie within the chunk).
#' @param daily `TRUE` for temperature, `FALSE` for monthly precipitation.
#' @return Integer vector of layer indices.
chunk_layer_index <- function(year_month, year, m1, daily) {
  first <- as.Date(sprintf("%d-%02d-01", year, m1))

  # ---- check ----
  if (year_month < first || lubridate::year(year_month) != year) {
    cli::cli_abort("{format(year_month)} is outside the chunk starting {format(first)}.")
  }

  if (!daily) return(lubridate::month(year_month) - m1 + 1L)

  offset <- as.integer(year_month - first)
  offset + seq_len(lubridate::days_in_month(year_month))
}

#' Expected number of layers in a chunk file.
chunk_n_layers <- function(year, m1, m2, daily) {
  months <- chunk_months(year, m1, m2)
  if (daily) sum(lubridate::days_in_month(months)) else length(months)
}

# ---- Request builders ---------------------------------------------------------

#' CDS inputs for one temperature statistic over a chunk.
build_temp_chunk_request <- function(year, m1, m2, statistic) {
  list(
    variable = I("2m_temperature"),
    year = as.character(year),
    month = I(sprintf("%02d", m1:m2)),
    day = I(sprintf("%02d", 1:31)),
    daily_statistic = statistic,
    time_zone = "utc+00:00",
    frequency = "1_hourly",
    area = request_area,
    data_format = "netcdf"
  )
}

#' CDS inputs for monthly precipitation over a chunk.
build_precip_chunk_request <- function(year, m1, m2) {
  list(
    variable = I("total_precipitation"),
    product_type = I("monthly_averaged_reanalysis"),
    year = I(as.character(year)),
    month = I(sprintf("%02d", m1:m2)),
    time = I("00:00"),
    area = request_area,
    data_format = "netcdf"
  )
}

#' Dataset name and request inputs for a raw chunk file.
#'
#' @return List: `dataset`, `inputs`.
request_for_file <- function(file) {
  p <- parse_chunk_filename(file)

  if (p$source == "precip") {
    list(dataset = precip_dataset, inputs = build_precip_chunk_request(p$year, p$m1, p$m2))
  } else {
    list(dataset = temp_dataset, inputs = build_temp_chunk_request(p$year, p$m1, p$m2, sub("^temp_", "", p$source)))
  }
}

# ---- Registry -----------------------------------------------------------------

registry_columns <- c("file", "job_id", "status", "attempts", "submitted_at")

#' Read the job registry (empty tibble if none yet).
read_registry <- function(path) {
  empty <- tibble::tibble(
    file = character(), job_id = character(), status = character(),
    attempts = integer(), submitted_at = character()
  )
  if (!file.exists(path)) return(empty)

  readr::read_csv(path, show_col_types = FALSE, col_types = readr::cols(.default = "c", attempts = "i"))[registry_columns]
}

#' Write the job registry.
write_registry <- function(registry, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(registry, path)
  invisible(path)
}

active_statuses <- c("submitted", "accepted", "running")
max_attempts <- 3L

#' Which raw files to submit next.
#'
#' A file is eligible if it is not on disk, has no active job in the registry,
#' and has been tried fewer than `max_attempts` times. Order of `needed` is
#' preserved (newest year first from [plan_chunks()]).
#'
#' @param needed Character vector of raw file names still wanted.
#' @param registry From [read_registry()].
#' @param on_disk Character vector of raw file names already present.
#' @param n_free Integer, how many more jobs may be submitted.
#' @return Character vector, at most `n_free` long.
pick_submissions <- function(needed, registry, on_disk, n_free) {
  if (n_free <= 0 || length(needed) == 0) return(character())

  active_files <- registry$file[registry$status %in% active_statuses]
  attempts <- stats::setNames(registry$attempts, registry$file)

  ok <- needed[
    !(needed %in% on_disk) &
      !(needed %in% active_files) &
      vapply(needed, function(f) is.na(attempts[f]) || attempts[f] < max_attempts, logical(1))
  ]

  utils::head(ok, n_free)
}

# ---- CDS API ------------------------------------------------------------------

cds_base <- "https://cds.climate.copernicus.eu/api/retrieve/v1/"

cds_call <- function(path, method = "GET", body = NULL, token = ecmwfr::wf_get_key(user = "ecmwfr")) {
  req <- httr2::request(paste0(cds_base, path)) %>%
    httr2::req_method(method) %>%
    httr2::req_headers("PRIVATE-TOKEN" = token) %>%
    httr2::req_error(is_error = function(r) FALSE) %>%
    httr2::req_timeout(120)
  if (!is.null(body)) req <- httr2::req_body_json(req, body)
  httr2::req_perform(req)
}

#' Submit one job without waiting.
#' @return List: `ok`, `job_id`, `message`.
cds_submit <- function(dataset, inputs) {
  resp <- cds_call(sprintf("processes/%s/execution", dataset), "POST", list(inputs = inputs))
  body <- tryCatch(httr2::resp_body_json(resp), error = function(e) list())

  if (httr2::resp_status(resp) %in% c(200, 201) && !is.null(body$jobID)) {
    list(ok = TRUE, job_id = body$jobID, message = "")
  } else {
    list(ok = FALSE, job_id = NA_character_, message = paste(httr2::resp_status(resp), body$detail %||% body$title %||% ""))
  }
}

#' Current status of one job (`NA` if the lookup fails).
cds_status <- function(job_id) {
  resp <- cds_call(paste0("jobs/", job_id))
  if (httr2::resp_status(resp) != 200) return(NA_character_)
  httr2::resp_body_json(resp)$status
}

#' Number of this account's jobs currently accepted or running on CDS.
cds_active_count <- function() {
  resp <- cds_call("jobs?limit=100")
  if (httr2::resp_status(resp) != 200) return(NA_integer_)
  jobs <- httr2::resp_body_json(resp)$jobs
  sum(vapply(jobs, function(j) j$status %in% c("accepted", "running"), logical(1)))
}

#' Download a finished job's result to `dest` (via a .part file).
#' @return `TRUE` if `dest` now exists with data.
cds_download <- function(job_id, dest) {
  resp <- cds_call(sprintf("jobs/%s/results", job_id))
  if (httr2::resp_status(resp) != 200) return(FALSE)

  href <- httr2::resp_body_json(resp)$asset$value$href
  part <- paste0(dest, ".part")
  ok <- tryCatch({
    httr2::request(href) %>% httr2::req_timeout(7200) %>% httr2::req_perform(path = part)
    TRUE
  }, error = function(e) FALSE)

  if (!(ok && file.exists(part) && file.size(part) > 0)) {
    unlink(part)
    return(FALSE)
  }

  # reanalysis-era5-land-monthly-means delivers a zip (one .nc inside)
  # whatever format was requested; detect by the "PK" magic bytes.
  if (identical(readBin(part, "raw", 2), as.raw(c(0x50, 0x4b)))) {
    inner <- utils::unzip(part, list = TRUE)$Name

    # ---- check ----
    if (length(inner) != 1) {
      cli::cli_abort("Expected exactly one file inside the downloaded zip, found {length(inner)}.")
    }

    exdir <- tempfile("cds_unzip_"); dir.create(exdir)
    on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
    utils::unzip(part, exdir = exdir)
    unlink(part)
    return(file.rename(file.path(exdir, inner), dest) || file.copy(file.path(exdir, inner), dest))
  }

  file.rename(part, dest)
}
