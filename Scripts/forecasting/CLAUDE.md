# GDO forecasting: framework and script map

Context for any session working on forecasting. **This file is the record of
status.** The whiteboard is its picture:
<https://claude.ai/artifact/9yAE6S6TNyxMgJzMsq9vGk> (page 1 framework,
page 2 script map; artifact slug `48a0722b-3a9e-431a-ab3a-240e0055bc05`).

Last checked against the board and repo: 11 December 2026 (branch `forecast_dev`).

## Keeping this up to date

Do this in the same session as the code change, without waiting to be asked.

1. Change the script's status and note in the tables below. Add new scripts,
   and move dropped ones to "Set aside".
2. Add one line to the change log at the bottom.
3. Make the same change on page 2 of the board. If the board can't be reached,
   say so and write "board not updated" in the log line.
4. Confirm with Katie before marking anything **Done**.

Statuses: **Done**, **In progress**, **Planned** (proposed name, no file yet),
**Set aside** (in the repo, not used). If this file and the repo disagree,
check the repo and fix this file.

## Framework

Corrected dengue data and three covariate groups feed INLA models. Every model
gets the same evaluation, one champion per stratum is published and the rest
run in shadow. Evaluation results feed back into model revision.

- **Models:** INLA only (the GLM/GAM stage was dropped). Covariates are added in
  order of complexity: temporal, then spatial, then climate. Baselines: naive,
  and the GDO nowcast method.
- **Horizon:** 1 to 6 months ahead (may be reduced later).
- **Response:** monthly cases after delay correction, plus nowcast months.
- **Training snapshot:** pinned to `Output/2026_08_01/` in `00_config.R`.
  Newer pipeline runs are not used until it is re-pinned.
- **Truth:** corrected cases; models are also scored against nowcast estimates.
- **Hindcast:** rolling origin from January 2016; training windows of 5, 7 and
  10 years and expanding; a country needs 36 observed months.
- **Scores:** CRPS on the log scale (main); PIT, 50% and 90% coverage; uMAE,
  uRMSE; peak timing, DTW distance; skill relative to both baselines.
- **Strata:** lead time × seasonality cluster × country size × endemicity and
  stability. Strata with fewer than 5 seasons are flagged as thin evidence.
- **Selection:** one champion per stratum, which must beat both baselines on the
  main score.
- **Shadow deployment:** the champion is published on the GDO; all other models
  keep running, logged and scored. Monthly refit, same scores.

| Covariates | Basic | Secondary |
|---|---|---|
| Temporal | Cases in the last recorded month; cases in the target month last year; mean cases in the target month over the last 5 years; mean and median season total over the last 4 complete seasons | Monthly share of the season, last 4 complete seasons |
| Spatial | Nearest-neighbour matrix; region (BYM2 not yet decided) | Connectivity neighbour matrix |
| Climate (ERA5, total-population weighted) | Mean, max and min temperature; total and mean daily rainfall | Days above a temperature-curve threshold; mean rainfall on rainy days |

Climate and case covariates use only what had been observed at each forecast
origin, so the lag grows with lead time.

## Script map

Paths are relative to `Scripts/forecasting/` unless they start with `Scripts/`.

### Shared data

| Script | Status | What it does |
|---|---|---|
| `Scripts/V1_Pipeline.R` | Done | Existing GDO run: delay correction and nowcast |
| `01_prepare_training_data.R` | Done | One country-month panel from history and nowcast |
| `02_data_summary.R` | Done | Season cluster, size and endemicity per country |
| `03_check_window_coverage.R` | Done | Enough data per country for each training window |

### Covariates

Temporal needs no covariate join, so it can be finished and modelled before the
spatial and climate work.

| Lane | Script | Status | What it does |
|---|---|---|---|
| Temporal | `covariates/temporal/01_case_covariates.R` | Done | Basic temporal covariates, saved as a CSV; the nowcast prior month is not built and waits on the group's origin decision |
| Temporal | `02_season_share.R` | Planned | Secondary: season share |
| Spatial | `01_neighbours_region.R` | Planned | Neighbour matrix and region from `base_map.gpkg` |
| Spatial | `02_connectivity.R` | Planned | Secondary: connectivity matrix |
| Climate 1 | `KJ_climate_covars/KJ_01_02_download_climate_data.R` | In progress | Daily ERA5. On disk: temperature 2015–19, rainfall 2015 |
| Climate 2 | `covariates/climate/00_climate_data_download_check.R` | Done | Files open with the right days and extent |
| Climate 3 | `covariates/climate/02_download_population.R` | Done | WorldPop rasters for weighting |
| Climate 4 | `KJ_climate_covars/KJ_02_09_extract_climate_data.R` | In progress | Daily country values; adapt paths and weights |
| Climate 5 | `KJ_climate_covars/02_10_generate_abs_exposure_df.R` | In progress | Season-month climate exposures; to adapt |
| Climate 6 | `04_calculate_monthly_variables.R` | Planned | Basic and secondary monthly variables |
| Climate, later | `update_climate_data.R` | Planned | Scheduled ERA5 download |
| Join | `join_covariates.R` | Planned | Combines all covariates from the spatial model on |

### Climate function scripts (goal: three)

All three are **Planned**; their folder is not decided.

| New script | Build from |
|---|---|
| `climate_download_functions.R` | `era5land_download_helpers.R`, `population_download_helpers.R`, `cds_chunk_helpers.R` |
| `climate_raster_functions.R` | `zonal_aggregate_helpers.R`, `covariates/climate/03_zonal_aggregate.R` |
| `climate_covariate_functions.R` | `climate_response_functions.R`, `KJ_climate_covars/00_process_climate_data_functions.R` |

The helper files are in `covariates/climate/utils/`.

### Models

All models enter evaluation at the same point.

| Script | Status | What it does |
|---|---|---|
| `models/00a_baseline_naive.R` | In progress | Persistence or last year's value; not yet run |
| `models/00b_baseline_nowcast.R` | Done | Nowcast method as a forecast; hindcast run |
| `models/02_inla_temporal.R` | Planned | INLA, temporal covariates. Build first |
| `models/03_inla_spatial.R` | Planned | Adds spatial structure |
| `models/04_inla_climate.R` | Planned | Adds climate covariates |

### Evaluation loop

| Script | Status | What it does |
|---|---|---|
| `run_stage0_fit.R` | Done | Fit check: each model fitted once on all data |
| `run_stage1_hindcast.R` | Done | Rolling-origin hindcast for every model |
| `run_stage1_score.R` | In progress | Scores by lead and stratum; nowcast truth still to separate |
| `validation/01_scoring.R` | Done | Scoring functions |
| `00_config.R` | Done | Horizons, windows, strata |
| `models/utils/forecast_helpers.R` | Done | Shared model rules |
| `notebook/forecast_evaluation_notebook.qmd` | In progress | Results report; shadow results to add |

### Selection and shadow deployment

| Script | Status | What it does |
|---|---|---|
| `select_champion.R` | Planned | Champion per stratum |
| `production/01_refit.R` | Planned | Monthly refit |
| `production/02_predict.R` | Planned | Publish champions, log shadows |
| `score_prospective.R` | Planned | Score logged forecasts |
| `operational_utility.R` | Planned | Did it call a "running well above" month in advance? |

### Set aside

| Script | Why |
|---|---|
| `covariates/climate/01_download_era5land.R`, `01b_stream_era5land.R` | ERA5-Land route replaced by the ERA5 scripts in `KJ_climate_covars/` |
| `KJ_climate_covars/KJ_02_08_generate_at_risk_pop_raster.R`, `00_generate_at_risk_pop_raster_functions.R` | At-risk weighting replaced by total population |
| `models/01_glm_ar1.R`, `models/utils/glm_factory.R` | GLM replaced by INLA |
| `validation/01_scoring_handrolled.R` | Replaced by `validation/01_scoring.R` |

## Known problems

- `run_stage0_fit.R` and `run_stage1_hindcast.R` pick up every `models/NN_*.R`
  file, so the set-aside `01_glm_ar1.R` still runs.
- The hindcast does not read the stage 0 diagnostics, so a model that fails the
  fit check is not blocked.
- The temperature curve in `00_process_climate_data_functions.R` has an extra
  `temp` factor. `climate_response_functions.R` has the corrected form.
- `KJ_02_09_extract_climate_data.R` and `02_10_generate_abs_exposure_df.R`
  source files from Kishen's repository that are not in this one.
- Open question: the climate backfill starts in 2015 but the hindcast starts
  in January 2016. Early origins have about a year of climate data, and a full
  10-year window only from about 2025. Download earlier years or limit how the
  climate model is compared.
- 12 countries had no ERA5-Land data and were set to be excluded from climate
  covariates (2 October 2026): BLM, COK, KIR, MAF, MDV, MHL, SXM, SYC, TON,
  TUV, VGB, WLF. Re-check them against the ERA5 files before excluding.

## To discuss with the group

- **Forecast origin and reporting lag** (raised 14 December 2026, not decided).
  Countries' last recorded months differ, so forecasting 1 to 6 months from
  each one gives each country different target months. Options:
  - forecast from each country's last recorded month;
  - use one origin, the prior month, with missing months filled by the nowcast
    (Katie's suggestion to consider);
  - use one origin, with the last recorded value and its age as covariates and
    no nowcast.

  In the 1 August 2026 run, 84 of 96 countries had data to July, but only 2 had
  a recorded July value: 49 were one month behind, 24 two or three, and 9 four
  or more.

## Board conventions (page 2)

- Colour: gray for data and models, purple for covariates, blue for evaluation.
- Done: dark fill. In progress: light fill, solid outline. Planned: white,
  dashed outline. Set aside: square corners, no fill, its own column.
- Inside a stage box: a step the data passes through, producing what the next
  step needs. Outside, with an arrow: settings, function files, optional extras
  and outputs.
- The board may have been moved or edited by hand: read it before changing it.

## Change log

- 2026-12-11: framework and script map agreed; file created.
- 2026-12-11: added the pinned snapshot, the climate-years question and the
  12-country check. No status changes; board not updated.
- 2026-12-14: added the forecast-origin question for the group. No status
  changes; board not updated.
- 2026-12-14: `01_case_covariates.R` started (step 1, reads the panel).
- 2026-12-14: temporal covariates use the last 4 complete seasons, not 5 years
  (seasons ending within 6 years, at least 2; set in `00_config.R`).
- 2026-12-15: added a basic temporal covariate, mean cases in the target month
  over the last 5 years (at least 2 years; settings in `00_config.R`).
- 2026-12-15: `01_case_covariates.R` runs end to end and saves
  `Output/forecasting/covariates/temporal/case_covariates_<snapshot>.csv`. The
  nowcast prior month was skipped for now (see "To discuss with the group").
- 2026-12-15: `01_case_covariates.R` marked Done for now (basic covariates only).
