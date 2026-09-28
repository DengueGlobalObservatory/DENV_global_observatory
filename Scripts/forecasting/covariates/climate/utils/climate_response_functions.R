#' ---
#' title: "climate_response_functions"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' Thermal-response and rainfall functions for the climate covariates pipeline
#' (Scripts/forecasting/covariates/climate/). Function definitions only: no
#' library() calls, no console output, and the only file read is the trait
#' table. Needs `cli` (errors) and base `utils`. Sourced by
#' 04_calculate_monthly_variables.R and by test_climate_response_functions.R.
#'
#'   load_aedes_thermal_traits()                  read + validate the trait table
#'   apply_briere_transformation()                Briere thermal-response curve
#'   apply_quadratic_transformation()             quadratic thermal-response curve
#'   apply_trait_response()                       one trait's response at `temp`
#'   calculate_aegypti_transmission_suitability() composite relative-R0(T) index
#'   compute_rainfall_spell_stats()               monthly precipitation summaries
#'
#' Trait parameters (Ae. aegypti q, Tmin, Tmax, Topt, each with 95% bounds) live
#' in reference/aedes_thermal_traits.csv rather than in code, so a parameter
#' update is a data change. Every curve is zero outside (Tmin, Tmax).
#'
#' Migrated from Scripts/forecasting/climate_covars/00_process_climate_data_functions.R
#' (K Joshi).
#'  Changes from the original:
#'   - Briere transformation: unchanged.
#'   - Quadratic transformation: an extra `temp` factor is removed, giving the
#'     standard -q(T - Tmin)(T - Tmax). The original put immature survival at
#'     ~25 (it is a probability) and lifespan at ~750 days, with both peaks
#'     ~3C above the published Topt. The corrected form peaks at the published
#'     Topt (survival 0.91, lifespan 29.7 days) and moves the composite index
#'     peak from 29.9C to 29.05C.
#'   - Composite index: reads trait parameters from the CSV instead of
#'     hard-coding them; renamed from `calulate_aegypti_transmission_suitability`.
#'   - Rainfall helper: adapted to calendar-month grain (the original slices by
#'     season month).
#'   - Not migrated: the season-month / season-phase wrappers, which return a
#'     wide season-relative table. This pipeline is long and calendar-month.
#'
#' Timeline:
#' ========
#' 25-09-2026: Created. Migrated from climate_covars/ (Stage 3 of
#'   planning/2026_forecast_evaluation/04_Climate_Covariate_Pipeline_Plan.md).
#' 25-09-2026: Quadratic transformation corrected (extra `temp` factor removed);
#'   flagged to K Joshi. Added input checks and roxygen docs.

# ---- Constants ------------------------------------------------------------
default_traits_path <- "Scripts/forecasting/covariates/climate/reference/aedes_thermal_traits.csv"

curve_types <- c("briere", "quadratic")

# ---- Trait table ----------------------------------------------------------

#' Read and validate the Ae. aegypti thermal-response trait table.
#'
#' Fails loudly on a missing file, missing columns, duplicate trait codes,
#' unknown curve types or inverted thermal limits, so a bad edit to the CSV
#' cannot flow silently into the covariates.
#'
#' @param path Path to the trait CSV, relative to the project root.
#' @return A data frame with one row per trait: `trait`, `trait_name`,
#'   `species`, `function_type` ("briere" or "quadratic"), and `q`, `tmin`,
#'   `tmax`, `topt` each with `_low` / `_high` 95% bounds.
load_aedes_thermal_traits <- function(path = default_traits_path) {
  # ---- check ----
  if (!file.exists(path)) {
    cli::cli_abort(c(
      "Trait table not found: {.path {path}}.",
      "i" = "Run from the DENV_global_observatory repo root."
    ))
  }

  traits <- utils::read.csv(path, stringsAsFactors = FALSE)

  # ---- check ----
  missing_cols <- setdiff(c("trait", "function_type", "q", "tmin", "tmax", "topt"), names(traits))
  if (length(missing_cols) > 0) {
    cli::cli_abort("Trait table {.path {path}} is missing column(s): {.val {missing_cols}}.")
  }
  if (anyDuplicated(traits$trait) > 0) {
    cli::cli_abort("Trait table {.path {path}} has duplicate trait codes: {.val {traits$trait[duplicated(traits$trait)]}}.")
  }

  bad_types <- setdiff(traits$function_type, curve_types)
  if (length(bad_types) > 0) {
    cli::cli_abort(c(
      "Unknown function_type in {.path {path}}: {.val {bad_types}}.",
      "i" = "Expected one of {.val {curve_types}}."
    ))
  }
  if (any(traits$tmin >= traits$tmax)) {
    cli::cli_abort("Trait table {.path {path}} has `tmin` >= `tmax` for: {.val {traits$trait[traits$tmin >= traits$tmax]}}.")
  }

  traits
}

# ---- Thermal-response curves ----------------------------------------------

#' Check the arguments shared by the two thermal-response curves.
#'
#' @inheritParams apply_briere_transformation
#' @return `TRUE`, invisibly. Aborts if `temp` is not numeric or the limits are
#'   not a single `tmin` below a single `tmax`.
check_thermal_inputs <- function(temp, tmin, tmax) {
  # ---- check ----
  if (!is.numeric(temp)) {
    cli::cli_abort("`temp` must be numeric, not {.cls {class(temp)}}.")
  }
  limits_ok <- is.numeric(tmin) && is.numeric(tmax) &&
    length(tmin) == 1L && length(tmax) == 1L && tmin < tmax
  if (!limits_ok) {
    cli::cli_abort("`tmin` and `tmax` must each be a single number, with `tmin` below `tmax`.")
  }

  invisible(TRUE)
}

#' Briere thermal-response curve.
#'
#' `q * T * (T - Tmin) * sqrt(Tmax - T)` between `tmin` and `tmax`, 0 outside.
#'
#' @param temp Numeric vector of temperatures (deg C).
#' @param tmin,tmax Lower and upper thermal limits (deg C), `tmin < tmax`.
#' @param q Scaling constant.
#' @return Numeric vector the same length as `temp`.
apply_briere_transformation <- function(temp, tmin, tmax, q) {
  # ---- check ----
  check_thermal_inputs(temp, tmin, tmax)

  ifelse(temp <= tmin | temp >= tmax,
         0,
         q * temp * (temp - tmin) * ((tmax - temp)^0.5))
}

#' Quadratic thermal-response curve.
#'
#' The standard form `-q * (T - Tmin) * (T - Tmax)` between `tmin` and `tmax`,
#' 0 outside. Positive inside the range because `T - Tmax` is negative there;
#' peaks at the midpoint, which matches the published Topt for the quadratic
#' traits. (K Joshi's original multiplied by an extra `T`; see the file header.)
#'
#' @inheritParams apply_briere_transformation
#' @return Numeric vector the same length as `temp`.
apply_quadratic_transformation <- function(temp, tmin, tmax, q) {
  # ---- check ----
  check_thermal_inputs(temp, tmin, tmax)

  ifelse(temp <= tmin | temp >= tmax,
         0,
         -q * (temp - tmin) * (temp - tmax))
}

#' Response of one life-history trait at `temp`.
#'
#' Looks the trait up in the trait table and applies the curve type recorded
#' for it there.
#'
#' @inheritParams apply_briere_transformation
#' @param traits Trait table from [load_aedes_thermal_traits()].
#' @param trait Trait code, e.g. `"lf"` or `"PDR"`.
#' @return Numeric vector the same length as `temp`.
apply_trait_response <- function(temp, traits, trait) {
  row <- traits[traits$trait == trait, ]

  # ---- check ----
  if (nrow(row) != 1) {
    cli::cli_abort("Expected exactly one row for trait {.val {trait}}, found {nrow(row)}.")
  }

  # transform_fn's `switch()` default arm below is also a check (unknown
  # function_type), inline because it doubles as the dispatch itself.
  transform_fn <- switch(
    row$function_type,
    briere = apply_briere_transformation,
    quadratic = apply_quadratic_transformation,
    cli::cli_abort("Unknown function_type {.val {row$function_type}} for trait {.val {trait}}.")
  )

  transform_fn(temp, tmin = row$tmin, tmax = row$tmax, q = row$q)
}

# ---- Composite relative-R0(T) index ---------------------------------------

#' Composite temperature-dependent transmission suitability (relative R0).
#'
#' Combines all eight traits: biting rate squared, transmission and infection
#' probability, survival through the extrinsic incubation period, and a
#' mosquito-abundance term built from fecundity, immature survival,
#' development rate and adult mortality. A relative index, not an absolute R0.
#' Not additive across days, so aggregate by mean, never by sum.
#'
#' @inheritParams apply_briere_transformation
#' @param traits Trait table from [load_aedes_thermal_traits()].
#' @return Numeric vector the same length as `temp`; 0 outside the range where
#'   all traits are positive.
calculate_aegypti_transmission_suitability <- function(temp,
                                                       traits = load_aedes_thermal_traits()) {
  trait_response <- function(trait) apply_trait_response(temp, traits, trait)

  biting_rate <- trait_response("a")
  transmission_prob <- trait_response("b")
  infection_prob <- trait_response("c")
  lifespan <- trait_response("lf")
  mortality_rate <- 1 / lifespan
  parasite_devo_rate <- trait_response("PDR")

  fecundity <- trait_response("EFD")
  mosquito_dev_rate <- trait_response("MDR")
  immature_survival <- trait_response("pEA")

  mosquito_abundance <- (fecundity * immature_survival * mosquito_dev_rate) / (mortality_rate^2)

  ((biting_rate^2) * transmission_prob * infection_prob *
    exp(-mortality_rate / parasite_devo_rate) * mosquito_abundance) / mortality_rate
}

# ---- Rainfall spells --------------------------------------------------------

#' Precipitation summaries for one country-month.
#'
#' @param ppt Numeric vector of daily precipitation (mm) for a single
#'   iso3 x calendar-month group, in date order, with no missing values.
#' @param thresh Rainy-day threshold (mm/day). Days at or above it are rainy.
#' @return Named numeric vector: `precip_total`, `precip_mean`, `rainy_days`,
#'   `longest_rainy_spell`, `longest_dry_spell`. All `NA` for an empty series.
compute_rainfall_spell_stats <- function(ppt, thresh = 1) {
  # ---- check ----
  if (!is.numeric(ppt)) {
    cli::cli_abort("`ppt` must be numeric, not {.cls {class(ppt)}}.")
  }
  if (anyNA(ppt)) {
    cli::cli_abort(c(
      "`ppt` has {sum(is.na(ppt))} missing value(s).",
      "i" = "Spell counts are undefined across gaps; resolve missing days upstream."
    ))
  }

  # Empty input is valid (documented in @return), not an error - this is the
  # function's own action logic for that case, not a check.
  if (length(ppt) == 0) {
    return(c(
      precip_total = NA_real_,
      precip_mean = NA_real_,
      rainy_days = NA_real_,
      longest_rainy_spell = NA_real_,
      longest_dry_spell = NA_real_
    ))
  }

  is_rainy <- ppt >= thresh
  rainy_runs <- rle(is_rainy)
  dry_runs <- rle(!is_rainy)

  c(
    precip_total = sum(ppt),
    precip_mean = mean(ppt),
    rainy_days = sum(is_rainy),
    longest_rainy_spell = if (any(rainy_runs$values)) max(rainy_runs$lengths[rainy_runs$values]) else 0,
    longest_dry_spell = if (any(dry_runs$values)) max(dry_runs$lengths[dry_runs$values]) else 0
  )
}
