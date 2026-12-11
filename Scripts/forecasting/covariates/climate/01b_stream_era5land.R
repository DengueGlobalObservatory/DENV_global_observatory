#!/usr/bin/env Rscript

#' ---
#' title: "01b_stream_era5land"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Stages 4 + 6 as one long-running, restartable job. Requests ERA5-Land from
#' CDS in whole-year chunks (see utils/cds_chunk_helpers.R for why: CDS queues
#' requests for hours and caps queued requests per dataset, so a few large
#' requests beat hundreds of small ones), and as each chunk's files arrive,
#' extracts country values for every month in it (same functions as
#' 03_zonal_aggregate.R) and writes per-month tables.
#'
#' Loop (every `poll_seconds`):
#'   1. update job states from CDS; download any that finished
#'   2. submit more requests while fewer than `max_in_flight` are active on CDS
#'      (newest year first, so a partial run still has the recent years)
#'   3. extract any chunk whose raw files are all on disk
#' Everything is recorded on disk - the job registry (`registry_path`) and the
#' country tables - so the script can be stopped and restarted at any time and
#' resumes without losing submitted jobs. A month is done when every extracted
#' country has a row in its table; the trailing overwrite window (ERA5-Land
#' revises recent months) is always redone.
#'
#' `delete_raw` is FALSE by default (raw files kept for Stage 6 validation).
#' The raw cache lives outside Dropbox (`raw_dir`); a full 15-year history is
#' ~60GB.
#'
#' Input : CDS credentials (ecmwfr key "ecmwfr"); population rasters (Stage 5,
#'         downloaded on demand)
#' Output: Output/forecasting/covariates/climate/country_tables/
#'
#' Timeline:
#' ========
#' 29-09-2026: Created (month-at-a-time, wf_request_batch).
#' 03-10-2026: Rewritten for year chunks, direct CDS API, persistent job
#'   registry and an in-flight cap, after the per-dataset queue cap stalled the
#'   month-at-a-time version.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(magrittr)
  library(cli)
})

# ---- Locate project root ---------------------------------------
if (!dir.exists("Output") && dir.exists("../../../../..")) setwd("../../../../..")
if (!dir.exists("Output")) {
  cli::cli_abort("Run from the DENV_global_observatory repo root (cannot find {.path Output/}).")
}

source("Scripts/forecasting/covariates/climate/utils/era5land_download_helpers.R")
source("Scripts/forecasting/covariates/climate/utils/population_download_helpers.R")
source("Scripts/forecasting/covariates/climate/utils/zonal_aggregate_helpers.R")
source("Scripts/forecasting/covariates/climate/utils/cds_chunk_helpers.R")

# ---- Config (edit freely) ---------------------------------------
country_config_path <- "pages/country/country-config.csv"
climate_dir <- "Output/forecasting/covariates/climate"
cache_dir <- Sys.getenv("GDO_CACHE_DIR", path.expand("~/gdo_cache"))   # outside Dropbox
raw_dir <- file.path(cache_dir, "era5land_chunks")
registry_path <- file.path(cache_dir, "cds_jobs.csv")
pop_dir <- file.path(climate_dir, "population")
tables_dir <- Sys.getenv("GDO_TABLES_DIR", file.path(climate_dir, "country_tables"))
extract_all_countries <- TRUE
delete_raw <- FALSE
max_in_flight <- 2L        # jobs accepted/running on CDS at once; the queue cap rejected 4+
poll_seconds <- as.integer(Sys.getenv("GDO_POLL_SECONDS", "600"))
max_hours <- as.numeric(Sys.getenv("GDO_MAX_HOURS", "Inf"))  # jobs stay on CDS if the loop stops
# Test-run restrictions, e.g. GDO_ONLY_YEARS=2012 GDO_ONLY_KINDS=precip
only_years <- if (nzchar(Sys.getenv("GDO_ONLY_YEARS"))) as.integer(strsplit(Sys.getenv("GDO_ONLY_YEARS"), ",")[[1]]) else NULL
# Trailing months to re-extract every cycle because ERA5-Land revises recent
# data. 0 during the one-off backfill (it only wasted CPU each 10-minute cycle);
# set to 3 (GDO_OVERWRITE_MONTHS=3, or trailing_overwrite_months) once this runs
# as the regular monthly update.
overwrite_months <- as.integer(Sys.getenv("GDO_OVERWRITE_MONTHS", "0"))
only_kinds <- if (nzchar(Sys.getenv("GDO_ONLY_KINDS"))) strsplit(Sys.getenv("GDO_ONLY_KINDS"), ",")[[1]] else c("precip", "temperature")  # precip first: quick jobs

# ---- Setup ------------------------------------------------------------

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

# message() prints immediately (cli_warn/warning() are held until the script
# ends, which hid a failing run in the first version).
say <- function(...) message(format(Sys.time(), "%d %b %H:%M"), "  ", ...)
warn_now <- function(...) message(format(Sys.time(), "%d %b %H:%M"), "  WARNING: ", ...)

polys <- load_country_polygons(country_config_path, all_countries = extract_all_countries)
iso3_all <- polys$iso3

# Last month ERA5-Land should have fully released: a month only counts once it
# is at least 10 days old (found 2026-10-03: September was not yet in the
# monthly-means product on 3 Oct, which made the 2026 chunk one layer short).
date_end <- lubridate::floor_date(Sys.Date() - 10, "month") - 1
date_start <- lubridate::floor_date(Sys.Date() - lubridate::years(default_backfill_years), "year")
all_months <- month_sequence(date_start, date_end)

pop_weights <- list()
template <- NULL
get_weights <- function(year_month) {
  key <- as.character(resolve_wp_year(lubridate::year(year_month)))
  if (is.null(pop_weights[[key]])) {
    pop_weights[[key]] <<- align_population(download_wp_population(as.numeric(key), pop_dir), template)
  }
  pop_weights[[key]]
}

# What each kind needs from CDS.
kind_sources <- list(
  temperature = c("temp_daily_mean", "temp_daily_minimum", "temp_daily_maximum"),
  precip = "precip"
)

#' Chunks still needing work for one kind, as a tibble with year, m1, m2.
chunks_for <- function(kind) {
  todo <- months_to_extract(all_months, read_done_months(tables_dir, kind), iso3_all, overwrite_months)
  chunks <- plan_chunks(todo)
  if (!is.null(only_years)) chunks <- dplyr::filter(chunks, year %in% only_years)
  chunks
}

#' Raw file names for one kind's chunk table.
files_for <- function(kind, chunks) {
  unlist(lapply(seq_len(nrow(chunks)), function(i) {
    chunk_file(kind_sources[[kind]], chunks$year[i], chunks$m1[i], chunks$m2[i])
  }))
}

# ---- Main loop --------------------------------------------------------

t_start <- Sys.time()
say("Streaming run started: ", length(all_months), " months in range, ", length(iso3_all), " countries, raw files in ", raw_dir)

repeat {
  registry <- read_registry(registry_path)
  chunks <- lapply(stats::setNames(only_kinds, only_kinds), chunks_for)
  needed <- unlist(lapply(only_kinds, function(k) files_for(k, chunks[[k]])), use.names = FALSE)

  if (length(needed) == 0) {
    say("Nothing left to do - all months have tables.")
    break
  }

  # ---- 1. update job states and download finished jobs ----
  for (i in which(registry$status %in% active_statuses)) {
    f <- registry$file[i]
    st <- cds_status(registry$job_id[i])
    if (is.na(st)) next

    if (st == "successful") {
      say("Job done, downloading ", f)
      if (cds_download(registry$job_id[i], file.path(raw_dir, f))) {
        registry$status[i] <- "downloaded"
      } else {
        warn_now("Download of ", f, " failed; will retry next cycle.")
      }
    } else if (st %in% c("failed", "rejected", "dismissed", "deleted")) {
      warn_now("Job for ", f, " ended as '", st, "' (attempt ", registry$attempts[i], ").")
      registry$status[i] <- "failed"
    } else {
      registry$status[i] <- st
    }
  }
  write_registry(registry, registry_path)

  # ---- 2. submit more jobs up to the in-flight cap ----
  n_active <- cds_active_count()
  if (is.na(n_active)) {
    warn_now("Could not read the CDS job list; skipping submissions this cycle.")
  } else {
    on_disk <- list.files(raw_dir, pattern = "\\.nc$")
    # Re-read each cycle so the cap can be changed without restarting: write a
    # number to <cache_dir>/max_in_flight.txt.
    cap_file <- file.path(cache_dir, "max_in_flight.txt")
    cap <- suppressWarnings(as.integer(if (file.exists(cap_file)) readLines(cap_file, n = 1) else NA))
    if (!is.na(cap) && cap != max_in_flight) {
      say("max_in_flight changed to ", cap)
      max_in_flight <- cap
    }
    to_submit <- pick_submissions(needed, registry, on_disk, max_in_flight - n_active)

    for (f in to_submit) {
      req <- request_for_file(f)
      res <- cds_submit(req$dataset, req$inputs)

      if (res$ok) {
        say("Submitted ", f, " (job ", substr(res$job_id, 1, 8), ")")
        prev <- registry$attempts[registry$file == f]
        registry <- registry %>%
          dplyr::filter(file != f) %>%
          dplyr::bind_rows(tibble::tibble(
            file = f, job_id = res$job_id, status = "accepted",
            attempts = (if (length(prev) == 0) 0L else prev[1]) + 1L,
            submitted_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
          ))
        write_registry(registry, registry_path)
      } else {
        warn_now("Submit of ", f, " refused: ", res$message, " - will retry next cycle.")
        break  # likely the queue cap; stop submitting this cycle
      }
    }
  }

  # ---- 3. extract any chunk whose raw files are all on disk ----
  on_disk <- list.files(raw_dir, pattern = "\\.nc$")
  for (kind in only_kinds) {
    ch <- chunks[[kind]]
    for (i in seq_len(nrow(ch))) {
      files <- chunk_file(kind_sources[[kind]], ch$year[i], ch$m1[i], ch$m2[i])
      if (!all(files %in% on_disk)) next

      say("Extracting ", kind, " ", ch$year[i], " (months ", ch$m1[i], "-", ch$m2[i], ")")
      ok <- tryCatch({
        if (is.null(template)) template <<- read_era5_raster(file.path(raw_dir, files[1]))[[1]]
        todo_months <- months_to_extract(
          all_months, read_done_months(tables_dir, kind), iso3_all, overwrite_months
        )
        process_chunk(kind, raw_dir, ch$year[i], ch$m1[i], ch$m2[i], polys, get_weights, tables_dir,
                      months = todo_months)
        TRUE
      }, error = function(e) {
        warn_now("Extraction failed for ", kind, " ", ch$year[i], ": ", conditionMessage(e))
        FALSE
      })

      if (ok && delete_raw) unlink(file.path(raw_dir, files))
    }
  }

  # ---- loop control ----
  elapsed_h <- as.numeric(difftime(Sys.time(), t_start, units = "hours"))
  if (elapsed_h > max_hours) {
    say("max_hours reached; stopping. Submitted jobs stay on CDS and are picked up on the next run.")
    break
  }
  Sys.sleep(poll_seconds)
}

say("Streaming run finished.")
