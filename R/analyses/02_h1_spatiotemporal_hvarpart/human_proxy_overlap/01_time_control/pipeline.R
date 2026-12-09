#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#      Demography and land-use overlap in spatial H1: one
#      time-controlled HVarPart model per record with the
#      demography and land-use proxies as separate groups
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Defines one overlap run of spatial H1.
# Run with:
#   R/analyses/02_h1_spatiotemporal_hvarpart/human_proxy_overlap/00_run.R
# Sourcing this script only declares targets; it does not execute them.
# One script serves every within-dataset overlap profile. The profile is
#   declared per store in the script_profile column of
#   R/analyses/00_profiles/pipeline_contracts.csv and is resolved from the
#   store the runner passes; calls without a registered store, such as
#   targets::tar_manifest(), see the default profile.
# Reads the shared single-proxy inputs store (analyses_h1/human_proxy_inputs)
#   read only, so the records, ages, proxies, and climate selection are those
#   of the single-proxy runs.

#----------------------------------------------------------#
# 0. Configure pipeline -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

data_pipeline_contracts <-
  readr::read_csv(
    here::here("R", "analyses", "00_profiles", "pipeline_contracts.csv"),
    show_col_types = FALSE
  )

profile_id_h1_overlap <-
  resolve_pipeline_profile(
    data_contracts = data_pipeline_contracts,
    script = file.path(
      "R", "analyses", "02_h1_spatiotemporal_hvarpart", "human_proxy_overlap",
      "01_time_control", "pipeline.R"
    ),
    store = targets::tar_path_store(),
    data_storage_path = data_storage_path,
    default_profile =
      "within_dataset_spd_kk10_overlap_spd_buffer_common_cohort_time_control"
  )

path_tables <-
  here::here(
    "Outputs", "Tables", "H1", "Proxies", "Overlap", profile_id_h1_overlap
  )

store_inputs <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_inputs"
  )

runner_inputs <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R"

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # Why: Fingerprint the shared inputs so changes to records, windows,
  #   climate selections, or settings invalidate this run.
  targets::tar_target(
    name = "fingerprint_h1_overlap_inputs",
    command = compute_target_store_fingerprint(
      store = store_inputs,
      target_names = c(
        "data_h1_proxy_windows",
        "h1_proxy_config",
        "h1_proxy_response_variables",
        "data_h1_proxy_meta",
        "data_h1_proxy_record_units",
        "data_h1_proxy_record_climate"
      ),
      runner = runner_inputs
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Track the profile registry so a changed overlap profile reruns.
  targets::tar_target(
    name = "file_h1_overlap_profiles",
    command = here::here(
      "R", "analyses", "00_profiles", "analysis_profiles.csv"
    ),
    format = "file"
  ),
  # Why: Import the age windows of every proxy from the shared inputs.
  targets::tar_target(
    name = "data_h1_overlap_windows",
    command = {
      fingerprint_h1_overlap_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_windows",
        runner = runner_inputs
      )
    }
  ),
  # Why: Resolve this store's profile to its proxy columns, window, and
  #   single-proxy profiles.
  targets::tar_target(
    name = "data_h1_overlap_specification",
    command = build_human_overlap_specifications(
      data_profiles = load_analysis_profiles(file_h1_overlap_profiles),
      data_windows = data_h1_overlap_windows
    ) |>
      dplyr::filter(.data[["model_id"]] == profile_id_h1_overlap)
  ),
  # Why: Stop early unless the store resolves to one within-dataset profile.
  targets::tar_target(
    name = "check_h1_overlap_specification",
    command = assertthat::assert_that(
      nrow(data_h1_overlap_specification) == 1L,
      all(
        dplyr::pull(data_h1_overlap_specification, "analytical_unit") ==
          "within_dataset"
      ),
      msg = "The store does not resolve to one within-dataset overlap profile."
    )
  ),
  # Why: Import the shared seed and thresholds of the single-proxy runs.
  targets::tar_target(
    name = "h1_overlap_config",
    command = {
      fingerprint_h1_overlap_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "h1_proxy_config",
        runner = runner_inputs
      )
    }
  ),
  # Why: Import the shared response columns.
  targets::tar_target(
    name = "h1_overlap_response_variables",
    command = {
      fingerprint_h1_overlap_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "h1_proxy_response_variables",
        runner = runner_inputs
      )
    }
  ),
  # Why: Import the record histories of this profile's window.
  targets::tar_target(
    name = "data_h1_overlap_units",
    command = {
      fingerprint_h1_overlap_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_record_units",
        runner = runner_inputs
      ) |>
        dplyr::filter(
          .data[["window_id"]] ==
            dplyr::pull(data_h1_overlap_specification, "window_id"),
          check_h1_overlap_specification
        )
    }
  ),
  # Why: Import the climate block selected once for each of these records,
  #   the same block every single-proxy run used.
  targets::tar_target(
    name = "data_h1_overlap_climate",
    command = {
      fingerprint_h1_overlap_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_record_climate",
        runner = runner_inputs
      ) |>
        dplyr::semi_join(
          data_h1_overlap_units,
          by = dplyr::join_by("window_id", "dataset_id")
        )
    }
  ),
  # Why: Attach the demography and land-use proxies as separate groups to
  #   the shared climate block of every record.
  targets::tar_target(
    name = "data_h1_overlap_designs",
    command = prepare_human_overlap_hvarpart_designs(
      data_units = data_h1_overlap_units |>
        dplyr::select(dplyr::all_of(c("dataset_id", "data_merge"))),
      data_climate_selection = data_h1_overlap_climate |>
        dplyr::select(-dplyr::all_of("window_id")),
      unit_columns = "dataset_id",
      demography_column =
        dplyr::pull(data_h1_overlap_specification, "demography_column"),
      land_use_column =
        dplyr::pull(data_h1_overlap_specification, "land_use_column"),
      drop_rows_without_human = FALSE,
      max_cor = h1_overlap_config[["max_cor"]],
      max_vif = h1_overlap_config[["max_vif"]]
    )
  ),
  # Why: Fit one overlap model per record where both proxies vary and the
  #   extra predictor keeps the residual-df minimum.
  targets::tar_target(
    name = "output_h1_overlap_fits",
    command = fit_human_overlap_models(
      data_designs = data_h1_overlap_designs,
      response_vars = h1_overlap_response_variables,
      unit_columns = "dataset_id",
      model_fitter = fit_human_overlap_record_model,
      seed = h1_overlap_config[["seed"]],
      min_unique_ages = h1_overlap_config[["min_unique_ages"]],
      min_residual_df = h1_overlap_config[["min_temporal_residual_df"]]
    )
  ),
  # Why: Stop on any caught fit error instead of reporting partial results.
  targets::tar_target(
    name = "check_h1_overlap_model_errors",
    command = output_h1_overlap_fits |>
      dplyr::filter(!is.na(.data[["error_message"]])) |>
      nrow() |>
      magrittr::equals(0L) |>
      assertthat::assert_that(
        msg = "Overlap model errors occurred; see output_h1_overlap_fits."
      )
  ),
  # Why: Publish an explicit status for every record of the run.
  targets::tar_target(
    name = "table_h1_overlap_status",
    command = output_h1_overlap_fits |>
      dplyr::select(
        -dplyr::all_of(c("predictor_vars", "result"))
      ) |>
      dplyr::mutate(profile_id = profile_id_h1_overlap, .before = 1L)
  ),
  # Why: Extract the commonality fractions of every fitted record.
  targets::tar_target(
    name = "data_h1_overlap_commonality",
    command = {
      check_h1_overlap_model_errors

      summarise_hvarpart_commonality_fractions(
        data_fits = output_h1_overlap_fits,
        id_columns = "dataset_id",
        fit_element = "overlap_hvarpart"
      )
    }
  ),
  # Why: Prove that the fractions of every record sum to its total
  #   adjusted R2, computed independently of the partitioning.
  targets::tar_target(
    name = "table_h1_overlap_commonality_check",
    command = validate_hvarpart_commonality_totals(
      data_commonality = data_h1_overlap_commonality,
      data_components = output_h1_overlap_fits |>
        dplyr::filter(is.finite(.data[["total_adjusted_r_squared"]])) |>
        dplyr::mutate(model_profile = "human_overlap") |>
        dplyr::select(
          dplyr::all_of(c(
            "dataset_id", "model_profile", "total_adjusted_r_squared"
          ))
        ),
      id_columns = "dataset_id",
      model_profile = "human_overlap"
    ) |>
      dplyr::mutate(profile_id = profile_id_h1_overlap, .before = 1L)
  ),
  # Why: Publish the commonality fractions with the run identifier.
  targets::tar_target(
    name = "table_h1_overlap_commonality",
    command = data_h1_overlap_commonality |>
      dplyr::mutate(profile_id = profile_id_h1_overlap, .before = 1L)
  ),
  # Why: Reduce the fractions to the reported overlap categories, after the
  #   sum check has passed.
  targets::tar_target(
    name = "table_h1_overlap_categories",
    command = {
      table_h1_overlap_commonality_check

      classify_human_overlap_fractions(
        data_commonality = data_h1_overlap_commonality,
        id_columns = "dataset_id",
        structure_group = "time"
      ) |>
        dplyr::mutate(profile_id = profile_id_h1_overlap, .before = 1L)
    }
  ),
  # Why: Describe how closely the two proxies follow each other within each
  #   record.
  targets::tar_target(
    name = "table_h1_overlap_correlation",
    command = compute_human_proxy_within_unit_correlation(
      data_units = data_h1_overlap_units,
      unit_columns = "dataset_id",
      demography_column =
        dplyr::pull(data_h1_overlap_specification, "demography_column"),
      land_use_column =
        dplyr::pull(data_h1_overlap_specification, "land_use_column")
    ) |>
      dplyr::mutate(profile_id = profile_id_h1_overlap, .before = 1L)
  ),
  # Why: Export every run table to the run's own output folder.
  targets::tar_target(
    name = "files_h1_overlap_tables",
    command = {
      list_tables <-
        list(
          human_proxy_overlap__model_status__time_control =
            table_h1_overlap_status,
          human_proxy_overlap__commonality_fractions__time_control =
            table_h1_overlap_commonality,
          human_proxy_overlap__commonality_total_check__time_control =
            table_h1_overlap_commonality_check,
          human_proxy_overlap__fraction_categories__time_control =
            table_h1_overlap_categories,
          human_proxy_overlap__proxy_correlation__time_control =
            table_h1_overlap_correlation
        )

      vec_paths <-
        file.path(path_tables, stringr::str_c(names(list_tables), ".csv")) |>
        rlang::set_names(names(list_tables))

      save_collinearity_managed_hvarpart_tables(
        data_tables = list_tables,
        file_paths = vec_paths
      )
    },
    format = "file"
  )
)
