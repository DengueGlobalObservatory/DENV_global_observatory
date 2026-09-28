#' ---
#' title: "test_climate_response_functions"
#' author: "K M Susong"
#' ---
#'
#' Overview:
#' ========
#' testthat tests for utils/climate_response_functions.R:
#'   - trait table: shape, and loud failure on bad input
#'   - curves: zero outside [Tmin, Tmax], positive inside, peak at the
#'     published Topt, biologically plausible magnitudes (the check that
#'     caught the extra `temp` factor in K Joshi's original quadratic)
#'   - composite relative-R0 index: regression snapshot, peak location
#'   - rainfall spell statistics, including empty, all-dry and all-wet series
#'
#' The composite-index snapshot guards this implementation against accidental
#' change; it is not an independent reference (K Joshi's original differs by up
#' to ~0.22 on the peak-normalised curve because of the quadratic correction).
#'
#' Run from the repo root:
#'   Rscript -e 'testthat::test_file("Scripts/forecasting/covariates/climate/utils/test_climate_response_functions.R")'
#'
#' test_file() runs from this file's directory, so the file first moves to the
#' project root (found via renv.lock) for the root-relative paths the functions
#' use.
#'
#' Timeline:
#' ========
#' 25-09-2026: Created. Stage 3 of the climate covariate plan.
#' 25-09-2026: Quadratic tests updated for the corrected form; added
#'   plausibility, input-check and error-path tests.

suppressPackageStartupMessages({
  library(testthat)
})

# ---- Locate project root ---------------------------------------------------
withr::local_dir(rprojroot::find_root(rprojroot::has_file("renv.lock")))

source("Scripts/forecasting/covariates/climate/utils/climate_response_functions.R")

traits <- load_aedes_thermal_traits()

test_that("traits table has the expected shape", {
  expect_equal(nrow(traits), 8)
  expect_setequal(traits$trait, c("a", "EFD", "MDR", "pEA", "lf", "b", "c", "PDR"))
  expect_true(all(traits$function_type %in% c("briere", "quadratic")))
  expect_true(all(traits$tmin < traits$topt & traits$topt < traits$tmax))
})

test_that("each trait response is zero outside [Tmin, Tmax] and positive inside", {
  for (trait in traits$trait) {
    row <- traits[traits$trait == trait, ]
    temp <- seq(row$tmin - 5, row$tmax + 5, by = 0.1)
    response <- apply_trait_response(temp, traits, trait)
    inside <- temp > row$tmin & temp < row$tmax

    expect_true(all(response[!inside] == 0), info = trait)
    expect_true(all(response[inside] > 0), info = trait)
  }
})

test_that("briere trait responses peak near their published Topt", {
  for (trait in traits$trait[traits$function_type == "briere"]) {
    row <- traits[traits$trait == trait, ]
    temp <- seq(row$tmin, row$tmax, by = 0.05)
    peak_temp <- temp[which.max(apply_trait_response(temp, traits, trait))]

    expect_lt(abs(peak_temp - row$topt), 2, label = paste(trait, "peak vs Topt"))
  }
})

test_that("quadratic trait responses peak at their published Topt", {
  for (trait in traits$trait[traits$function_type == "quadratic"]) {
    row <- traits[traits$trait == trait, ]
    temp <- seq(row$tmin, row$tmax, by = 0.05)
    peak_temp <- temp[which.max(apply_trait_response(temp, traits, trait))]

    expect_lt(abs(peak_temp - row$topt), 0.5, label = paste(trait, "peak vs Topt"))
  }
})

test_that("quadratic trait responses have biologically plausible magnitudes", {
  # The original climate_covars version had an extra `temp` factor, which gave
  # immature survival ~25 (a probability) and lifespan ~750 days.
  temp <- seq(5, 45, by = 0.05)

  expect_lte(max(apply_trait_response(temp, traits, "pEA")), 1)
  expect_equal(max(apply_trait_response(temp, traits, "pEA")), 0.91, tolerance = 0.01)
  expect_equal(max(apply_trait_response(temp, traits, "lf")), 29.7, tolerance = 0.01)
})

test_that("quadratic transformation is the standard -q(T - Tmin)(T - Tmax) form", {
  expect_equal(apply_quadratic_transformation(20, tmin = 10, tmax = 30, q = 0.1), 10)
  expect_equal(apply_quadratic_transformation(c(10, 30, 5, 35), tmin = 10, tmax = 30, q = 0.1), c(0, 0, 0, 0))
})

test_that("apply_trait_response rejects unknown traits", {
  expect_error(apply_trait_response(25, traits, "not_a_trait"), "exactly one row")
})

test_that("composite index matches its regression snapshot", {
  # Snapshot of this implementation (standard quadratic), generated 2026-09-25.
  # Guards against accidental changes; not an independent reference. Kishen's
  # original (extra `temp` factor in the quadratic) differs from this by up to
  # ~0.22 on the peak-normalised curve.
  temp <- c(-5, 5, 10, 14, 15, 18, 20, 22, 24, 26, 28, 30, 32, 34, 36, 38, 40, 45)
  expected <- c(
    0, 0, 0, 0, 0, 0.016032542, 1.1152047, 13.975868, 75.760904, 225.62815,
    397.186, 399.51989, 189.49762, 17.412688, 0, 0, 0, 0
  )

  expect_equal(calculate_aegypti_transmission_suitability(temp), expected, tolerance = 1e-7)
})

test_that("composite index peaks near 29 C", {
  temp <- seq(10, 40, by = 0.05)
  peak_temp <- temp[which.max(calculate_aegypti_transmission_suitability(temp))]

  expect_gt(peak_temp, 28)
  expect_lt(peak_temp, 30)
})

test_that("composite index is zero outside the transmission-probability range, finite everywhere", {
  temp <- seq(-20, 60, by = 0.1)
  r0 <- calculate_aegypti_transmission_suitability(temp)
  b_row <- traits[traits$trait == "b", ]

  expect_false(anyNA(r0))
  expect_true(all(is.finite(r0)))
  expect_true(all(r0[temp <= b_row$tmin | temp >= b_row$tmax] == 0))
  expect_true(all(r0[temp > b_row$tmin & temp < b_row$tmax] >= 0))
})

test_that("compute_rainfall_spell_stats handles a known pattern", {
  ppt <- c(0, 0, 2, 3, 0, 5, 5, 5, 0, 0, 0, 1)
  stats <- compute_rainfall_spell_stats(ppt, thresh = 1)

  expect_equal(stats[["precip_total"]], 21)
  expect_equal(stats[["precip_mean"]], 21 / 12)
  expect_equal(stats[["rainy_days"]], 6)
  expect_equal(stats[["longest_rainy_spell"]], 3)
  expect_equal(stats[["longest_dry_spell"]], 3)
})

test_that("compute_rainfall_spell_stats handles all-dry, all-wet and empty series", {
  expect_equal(compute_rainfall_spell_stats(rep(0, 5))[["longest_rainy_spell"]], 0)
  expect_equal(compute_rainfall_spell_stats(rep(0, 5))[["longest_dry_spell"]], 5)
  expect_equal(compute_rainfall_spell_stats(rep(2, 4))[["longest_dry_spell"]], 0)
  expect_equal(compute_rainfall_spell_stats(rep(2, 4))[["longest_rainy_spell"]], 4)
  expect_true(all(is.na(compute_rainfall_spell_stats(numeric(0)))))
})

test_that("load_aedes_thermal_traits fails loudly on bad input", {
  expect_error(load_aedes_thermal_traits("no/such/file.csv"), "not found")

  write_variant <- function(edit) {
    path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
    utils::write.csv(edit(traits), path, row.names = FALSE)
    path
  }

  bad_type <- write_variant(function(x) { x$function_type[1] <- "cubic"; x })
  expect_error(load_aedes_thermal_traits(bad_type), "Unknown function_type")

  duplicated_trait <- write_variant(function(x) { x$trait[2] <- x$trait[1]; x })
  expect_error(load_aedes_thermal_traits(duplicated_trait), "duplicate")

  inverted_limits <- write_variant(function(x) { x$tmin[1] <- x$tmax[1] + 1; x })
  expect_error(load_aedes_thermal_traits(inverted_limits), "tmin")

  missing_column <- write_variant(function(x) x[, names(x) != "q"])
  expect_error(load_aedes_thermal_traits(missing_column), "missing column")
})

test_that("thermal-response curves reject bad inputs", {
  expect_error(apply_briere_transformation("20", 10, 30, 1), "numeric")
  expect_error(apply_briere_transformation(20, 30, 10, 1), "single number")
  expect_error(apply_quadratic_transformation(20, c(10, 11), 30, 1), "single number")
})

test_that("compute_rainfall_spell_stats rejects missing days and non-numeric input", {
  expect_error(compute_rainfall_spell_stats(c(1, NA, 2)), "missing value")
  expect_error(compute_rainfall_spell_stats("wet"), "numeric")
})
