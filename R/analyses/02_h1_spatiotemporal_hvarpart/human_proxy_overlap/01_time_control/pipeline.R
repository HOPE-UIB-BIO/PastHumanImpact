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
  # Fingerprint the shared input store (records, age windows, climate
  # selections, settings), so that this run is refitted whenever any of them
  # changes.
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
  # Track the analysis-profile registry as a file, so that editing an overlap
  # profile reruns the targets that depend on it.
  targets::tar_target(
    name = "file_h1_overlap_profiles",
    command = here::here(
      "R", "analyses", "00_profiles", "analysis_profiles.csv"
    ),
    format = "file"
  ),
  # Import the age window of every proxy from the shared inputs, because the
  # overlap run must use the windows of the single-proxy runs it is compared
  # with.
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
  # Resolve this store's profile to its two proxy columns, age window and
  # single-proxy profiles, which the later targets need to select data and match
  # results.
  targets::tar_target(
    name = "data_h1_overlap_specification",
    command = build_human_overlap_specifications(
      data_profiles = load_analysis_profiles(file_h1_overlap_profiles),
      data_windows = data_h1_overlap_windows
    ) |>
      dplyr::filter(.data[["model_id"]] == profile_id_h1_overlap)
  ),
  # Stop the build unless the store resolves to exactly one within-dataset
  # profile, so that a misconfigured store cannot fit the wrong models.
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
  # Import the seed and thresholds of the single-proxy runs, so that the overlap
  # models are fitted with the same settings.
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
  # Import the response columns of the single-proxy runs, so that both designs
  # explain the same pollen-assemblage properties.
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
  # Import the record histories within this profile's age window; they are the
  # data the overlap models are fitted to.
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
  # Import the climate block selected once for each record, the block every
  # single-proxy run used, so that climate is the same in both designs.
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
  # Attach the demography and land-use proxies as separate predictor groups to
  # each record's climate block, because two groups are needed to partition
  # their shared variation.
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
  # Fit one overlap model per record where both proxies vary and the residual-df
  # minimum still holds with the extra predictor; this is the core analysis of
  # the run.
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
  # Stop on any caught fit error, so that the run never reports results from a
  # partial set of models.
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
  # Publish a status for every record of the run, so that each record left out
  # of the results can be traced to its reason.
  targets::tar_target(
    name = "table_h1_overlap_status",
    command = output_h1_overlap_fits |>
      dplyr::select(
        -dplyr::all_of(c("predictor_vars", "result"))
      ) |>
      dplyr::mutate(profile_id = profile_id_h1_overlap, .before = 1L)
  ),
  # Extract the commonality fractions of every fitted record; all reported
  # quantities are built from them.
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
  # Check that the fractions of every record sum to its total adjusted R2,
  # computed independently of the partitioning, to catch partitioning errors
  # before anything is reported.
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
  # Publish the commonality fractions with the run identifier, so that every
  # reported category can be recomputed from them.
  targets::tar_target(
    name = "table_h1_overlap_commonality",
    command = data_h1_overlap_commonality |>
      dplyr::mutate(profile_id = profile_id_h1_overlap, .before = 1L)
  ),
  # Reduce the fractions to the reported categories (unique, common and joint
  # human fractions) once the sum check has passed; the summary pipeline reads
  # these.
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
  # Compute the correlation of the two proxies within each record, which is
  # needed to interpret their common fraction.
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
  # Write every run table to the run's own output folder, so that the results
  # can be read without the targets store.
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
