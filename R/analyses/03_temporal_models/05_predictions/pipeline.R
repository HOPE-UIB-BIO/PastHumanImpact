#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#               Temporal model predictions
#
#
#                   O. Mottl, V.A. Felde
#                         2024
#
#----------------------------------------------------------#
# Defines the temporal model predictions target graph.
# Run with:
#   R/analyses/03_temporal_models/00_run.R
# Sourcing this script only declares targets; it does not execute them.

#----------------------------------------------------------#
# 0. Configure pipeline -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

path_temporal_models <-
  file.path(data_storage_path, "Temporal_models")

path_model_dir <-
  file.path(path_temporal_models, "Mods")

path_prediction_dir <-
  file.path(path_temporal_models, "General_trends")

store_inputs <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "temporal_models/inputs"
  )

runner_temporal <-
  "R/analyses/03_temporal_models/00_run.R"

# Eligible models whose evaluation failed after repeated refits but which are
#   predicted anyway: their predicted trends were checked without refitting
#   (stable across chains and seeds, or no less stable than passing models of
#   the same proxy) by
#   `../99_manual_checks/diagnose_accepted_human_proxy_models.R`, which writes
#   `human_proxy_predictors__accepted_model_diagnosis.csv` to
#   `Outputs/Tables/Diagnostics/Temporal_models/`. Every other eligible model
#   must pass evaluation. Downstream analyses flag these models and report a
#   sensitivity run without them.
temporal_accepted_model_ids <-
  stringr::str_c(
    "predictor_temporal__",
    c(
      "hyde_3_5_land_use__Asia__Cold_Dry_Winter",
      "hyde_3_5_land_use__Latin_America__Temperate_Dry_Summer",
      "hyde_3_5_land_use__North_America__Cold_Without_dry_season_Hot_Summer",
      "hyde_3_5_land_use__North_America__Polar",
      "hyde_3_5_land_use__North_America__Temperate_Without_dry_season",
      "hyde_3_5_land_use__Oceania__Temperate_Without_dry_season",
      "kk10__North_America__Cold_Without_dry_season_Warm_Summer",
      "sqrt_spd__Asia__Cold_Without_dry_season_Warm_Summer"
    )
  )

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # Why: Fingerprint temporal inputs so new model data reach this pipeline
  #   store.
  targets::tar_target(
    name = "fingerprint_temporal_inputs",
    command = compute_target_store_fingerprint(
      store = store_inputs,
      target_names = "data_temporal_model",
      runner = runner_temporal
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Prepare temporal model so downstream targets share one canonical
  #   dataset.
  targets::tar_target(
    name = "data_temporal_model",
    command = {
      fingerprint_temporal_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_temporal_model",
        runner = runner_temporal
      )
    }
  ),
  # Why: Prepare temporal model predictions so downstream targets share one
  #   canonical dataset.
  targets::tar_target(
    name = "data_temporal_model_predictions",
    command = run_temporal_model_predictions(
      data_source = data_temporal_model,
      config_dir = path_temporal_models,
      model_dir = path_model_dir,
      prediction_dir = path_prediction_dir,
      rewrite = FALSE,
      max_prediction_draws = 1000L,
      prediction_range = "group_observed",
      accepted_model_ids = temporal_accepted_model_ids,
      verbose = TRUE
    ),
    cue = targets::tar_cue(mode = "always")
  )
)
