#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#               Temporal model configuration
#
#
#                   O. Mottl, V.A. Felde
#                         2024
#
#----------------------------------------------------------#
# Defines the temporal model configuration target graph.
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

# The input hash is not part of the specification: a data change flags a
#   model for refitting through resolve_temporal_model_input_changes()
#   instead of replacing its tuned configuration row with defaults.
temporal_specification_columns <-
  c(
    "model_id",
    "analysis",
    "variable",
    "region",
    "climatezone",
    "family_key",
    "requested_model_profile",
    "configuration_reference_hash"
  )

temporal_model_columns <-
  c("analysis", "variable", "region", "climatezone")

temporal_configuration_reference_hash <-
  rlang::hash(
    list(
      total_iterations = 3200,
      min_iterations_per_chain = 100,
      max_chains = 4,
      adapt_delta = 0.9,
      max_treedepth = 10,
      large_model_min_records = 100,
      large_model_total_iterations = 6400,
      large_model_adapt_delta = 0.95,
      large_model_max_treedepth = 12
    )
  )

# Sampler settings by family key. HYDE 3.5 land use (pooled zero part) needs
#   adapt_delta 0.99 and tree depth 12 to sample its records that are zero at
#   every age within the tolerated divergences (diagnostic refits of
#   2026-12-05). They are
#   kept out of the reference hash above, which would change the definition
#   of every model; the family key and both settings enter each model's
#   definition hash.
temporal_family_sampler_settings <-
  tibble::tibble(
    family_key = "zero_inflated_beta_logit_zero_by_age_pooled",
    adapt_delta = 0.99,
    max_treedepth = 12
  )

store_inputs <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "temporal_models/inputs"
  )

runner_temporal <-
  "R/analyses/03_temporal_models/00_run.R"

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # Why: Fingerprint temporal inputs so upstream changes invalidate this
  #   pipeline store.
  targets::tar_target(
    name = "fingerprint_temporal_inputs",
    command = compute_target_store_fingerprint(
      store = store_inputs,
      target_names = c(
        "data_temporal_model",
        "data_temporal_model_specifications",
        "temporal_model_input_hash"
      ),
      runner = runner_temporal
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Resolve the newest dated lifecycle table on every run, so state saved
  #   by the fitting stage (including per-model input hashes) is read back; a
  #   file target alone keeps the path it resolved first.
  targets::tar_target(
    name = "path_temporal_model_config_latest",
    command = file.path(
      path_temporal_models,
      RUtilpol::get_latest_file_name(
        file_name = "general_model_config_table",
        dir = path_temporal_models
      )
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Track temporal model config as a file target so file changes invalidate
  #   downstream results.
  targets::tar_target(
    name = "file_temporal_model_config",
    command = path_temporal_model_config_latest,
    format = "file"
  ),
  # Why: Prepare temporal model config source so downstream targets share one
  #   canonical dataset.
  targets::tar_target(
    name = "data_temporal_model_config_source",
    command = readr::read_csv(
      file_temporal_model_config,
      show_col_types = FALSE
    )
  ),
  # Why: Define temporal model input hash once so downstream targets use one
  #   reproducible value.
  targets::tar_target(
    name = "temporal_model_input_hash",
    command = {
      fingerprint_temporal_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "temporal_model_input_hash",
        runner = runner_temporal
      )
    }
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
  # Why: Hash each model's own input data so only models whose data changed
  #   are flagged for refitting.
  targets::tar_target(
    name = "data_temporal_model_input_hashes",
    command = compute_temporal_model_input_hashes(
      data_model = data_temporal_model,
      model_columns = temporal_model_columns
    )
  ),
  # Why: Prepare temporal model specifications so downstream targets share one
  #   canonical dataset.
  targets::tar_target(
    name = "data_temporal_model_specifications",
    command = {
      fingerprint_temporal_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_temporal_model_specifications",
        runner = runner_temporal
      )
    }
  ),
  # Why: Define temporal family key by model once so downstream targets use one
  #   reproducible value.
  targets::tar_target(
    name = "temporal_family_key_by_model",
    command = data_temporal_model_specifications |>
      dplyr::select(
        dplyr::all_of(c("model_id", "family_key"))
      ) |>
      tibble::deframe()
  ),
  # Why: Prepare temporal model config candidate so downstream targets share one
  #   canonical dataset.
  targets::tar_target(
    name = "data_temporal_model_config_candidate",
    command = build_model_config_table(
      data_model = data_temporal_model,
      analysis = "general_temporal",
      family_key = temporal_family_key_by_model,
      engine = "brms",
      model_profile = "within_stratum_dataset_fs",
      x_var = "age_ka",
      x_model_var = "age_ka_scaled",
      y_var = "value",
      group_var = "dataset_id",
      stratum_var = "stratum",
      smooth_basis = "cr",
      common_k = 8,
      group_k = 3,
      age_min = 0,
      age_max = 8500,
      timestep = 500,
      min_records = min_n_records_per_climate_zone,
      total_iterations = 3200,
      min_iterations_per_chain = 100,
      max_chains = 4,
      adapt_delta = 0.9,
      max_treedepth = 10,
      init = "random",
      seed_base = set_seed,
      large_model_min_records = 100,
      large_model_total_iterations = 6400,
      large_model_adapt_delta = 0.95,
      large_model_max_treedepth = 12,
      family_sampler_settings = temporal_family_sampler_settings
    ) |>
      dplyr::left_join(
        data_temporal_model_input_hashes,
        by = dplyr::join_by(!!!rlang::syms(temporal_model_columns)),
        relationship = "many-to-one"
      ) |>
      dplyr::mutate(
        is_active_model = TRUE
      ) |>
      resolve_temporal_configuration_reference(
        reference_hash = temporal_configuration_reference_hash,
        overwrite = TRUE
      ) |>
      compute_temporal_model_definition_hashes(
        definition_columns = temporal_specification_columns,
        hash_column = "specification_hash"
      )
  ),
  # Why: Prepare temporal model config current so downstream targets share one
  #   canonical dataset. Lifecycle tables saved before the chain
  #   initialisation was configurable receive `init = "random"`, which is what
  #   their models were fitted with.
  targets::tar_target(
    name = "data_temporal_model_config_current",
    command = data_temporal_model_config_source |>
      dplyr::mutate(
        is_active_model = TRUE
      ) |>
      resolve_temporal_model_init(
        default_init = "random"
      ) |>
      resolve_temporal_configuration_reference(
        reference_hash = temporal_configuration_reference_hash
      ) |>
      cast_temporal_model_configuration(
        data_candidate = data_temporal_model_config_candidate |>
          dplyr::select(-dplyr::all_of("specification_hash"))
      ) |>
      compute_temporal_model_definition_hashes(
        definition_columns = temporal_specification_columns,
        hash_column = "specification_hash"
      )
  ),
  # Why: Prepare temporal model config so downstream targets share one canonical
  #   dataset; models whose input data changed are flagged for refitting with
  #   their configured settings kept. The whole-file input hash identifies
  #   legacy hashes recorded from the same input file.
  targets::tar_target(
    name = "data_temporal_model_config",
    command = reconcile_temporal_model_configuration(
      data_current = data_temporal_model_config_current,
      data_candidate = data_temporal_model_config_candidate
    ) |>
      resolve_temporal_model_input_changes(
        data_input_hashes = data_temporal_model_input_hashes,
        legacy_input_hash = temporal_model_input_hash,
        model_columns = temporal_model_columns
      ) |>
      compute_temporal_model_definition_hashes()
  ),
  # Why: Materialize temporal model lifecycle audit so downstream reporting uses
  #   an auditable result.
  targets::tar_target(
    name = "table_temporal_model_lifecycle_audit",
    command = data_temporal_model_config |>
      dplyr::count(
        .data[["is_active_model"]],
        .data[["is_model_eligible"]],
        .data[["need_to_run"]],
        .data[["need_to_be_evaluated"]],
        .data[["prediction_written"]],
        name = "n_models"
      )
  )
)
