#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#      Demography and land-use overlap in temporal H1: one
#      spatially controlled HVarPart model per continental
#      group and age with the two proxies as separate groups
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Defines one overlap run of temporal H1.
# Run with:
#   R/analyses/02_h1_spatiotemporal_hvarpart/human_proxy_overlap/00_run.R
# Sourcing this script only declares targets; it does not execute them.
# One script serves every time-slice overlap profile. The profile is
#   declared per store in the script_profile column of
#   R/analyses/00_profiles/pipeline_contracts.csv and is resolved from the
#   store the runner passes; calls without a registered store, such as
#   targets::tar_manifest(), see the default profile.
# Reads the shared single-proxy inputs store (analyses_h1/human_proxy_inputs)
#   read only, so the units, proxies, and climate selection are those of the
#   single-proxy runs.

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
      "02_spatial_control", "pipeline.R"
    ),
    store = targets::tar_path_store(),
    data_storage_path = data_storage_path,
    default_profile =
      "time_slice_spd_kk10_overlap_spd_buffer_common_cohort_spatial_control"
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
  # Why: Fingerprint the shared inputs so changes to units, windows,
  #   climate selections, or settings invalidate this run.
  targets::tar_target(
    name = "fingerprint_h1_overlap_inputs",
    command = compute_target_store_fingerprint(
      store = store_inputs,
      target_names = c(
        "data_h1_proxy_windows",
        "h1_proxy_config",
        "h1_proxy_response_variables",
        "data_h1_proxy_slice_units",
        "data_h1_proxy_slice_climate"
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
  # Why: Stop early unless the store resolves to one time-slice profile.
  targets::tar_target(
    name = "check_h1_overlap_specification",
    command = assertthat::assert_that(
      nrow(data_h1_overlap_specification) == 1L,
      all(
        dplyr::pull(data_h1_overlap_specification, "analytical_unit") ==
          "time_slice"
      ),
      msg = "The store does not resolve to one time-slice overlap profile."
    )
  ),
  # Why: Import the shared seed, thresholds, and unit-set names.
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
  # Why: Name the continental-group-by-age unit set of this profile: the
  #   common cohort for the common window, all records for the native
  #   window.
  targets::tar_target(
    name = "h1_overlap_slice_set",
    command = dplyr::if_else(
      dplyr::pull(data_h1_overlap_specification, "age_window") ==
        "common_cohort",
      h1_overlap_config[["common_slice_set"]],
      h1_overlap_config[["native_slice_set"]]
    )
  ),
  # Why: Import the continental-group-by-age units of this profile's window.
  targets::tar_target(
    name = "data_h1_overlap_units",
    command = {
      fingerprint_h1_overlap_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_slice_units",
        runner = runner_inputs
      ) |>
        dplyr::filter(
          .data[["slice_set"]] == h1_overlap_slice_set,
          .data[["age"]] >=
            dplyr::pull(data_h1_overlap_specification, "age_min_bp"),
          .data[["age"]] <=
            dplyr::pull(data_h1_overlap_specification, "age_max_bp"),
          check_h1_overlap_specification
        )
    }
  ),
  # Why: Import the climate block selected once for each of these units,
  #   the same block every single-proxy run used.
  targets::tar_target(
    name = "data_h1_overlap_climate",
    command = {
      fingerprint_h1_overlap_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_slice_climate",
        runner = runner_inputs
      ) |>
        dplyr::semi_join(
          data_h1_overlap_units,
          by = dplyr::join_by("slice_set", "region", "age")
        )
    }
  ),
  # Why: Attach both proxies as separate groups to the shared climate block
  #   of every unit, removing records that lack either proxy at that age.
  targets::tar_target(
    name = "data_h1_overlap_designs",
    command = prepare_human_overlap_hvarpart_designs(
      data_units = data_h1_overlap_units |>
        dplyr::select(dplyr::all_of(c("region", "age", "data_merge"))),
      data_climate_selection = data_h1_overlap_climate |>
        dplyr::select(-dplyr::all_of("slice_set")),
      unit_columns = c("region", "age"),
      demography_column =
        dplyr::pull(data_h1_overlap_specification, "demography_column"),
      land_use_column =
        dplyr::pull(data_h1_overlap_specification, "land_use_column"),
      drop_rows_without_human = TRUE,
      max_cor = h1_overlap_config[["max_cor"]],
      max_vif = h1_overlap_config[["max_vif"]]
    )
  ),
  # Why: Fit one overlap model per unit with dbMEMs selected conditional on
  #   all three focal groups.
  targets::tar_target(
    name = "output_h1_overlap_fits",
    command = fit_human_overlap_models(
      data_designs = data_h1_overlap_designs,
      response_vars = h1_overlap_response_variables,
      unit_columns = c("region", "age"),
      model_fitter = fit_human_overlap_slice_model,
      seed = h1_overlap_config[["seed"]],
      permutations = h1_overlap_config[["permutations"]],
      alpha = h1_overlap_config[["alpha"]],
      min_unique_locations = h1_overlap_config[["min_unique_locations"]],
      min_residual_df = h1_overlap_config[["min_spatial_residual_df"]]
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
  # Why: Publish an explicit status and the selected dbMEMs of every unit.
  targets::tar_target(
    name = "table_h1_overlap_status",
    command = output_h1_overlap_fits |>
      dplyr::mutate(
        slice_set = h1_overlap_slice_set,
        selection_status_dbmem = purrr::map_chr(
          .data[["result"]],
          ~ purrr::pluck(.x, "selection_status", .default = NA_character_)
        ),
        selected_dbmem = purrr::map_chr(
          .data[["result"]],
          ~ stringr::str_c(
            purrr::pluck(.x, "selected_dbmem", .default = character()),
            collapse = ";"
          )
        )
      ) |>
      dplyr::select(
        -dplyr::all_of(c("predictor_vars", "result"))
      ) |>
      dplyr::mutate(profile_id = profile_id_h1_overlap, .before = 1L)
  ),
  # Why: Extract the commonality fractions of every fitted unit.
  targets::tar_target(
    name = "data_h1_overlap_commonality",
    command = {
      check_h1_overlap_model_errors

      summarise_hvarpart_commonality_fractions(
        data_fits = output_h1_overlap_fits,
        id_columns = c("region", "age"),
        fit_element = "overlap_hvarpart"
      )
    }
  ),
  # Why: Prove that the fractions of every unit sum to its total adjusted
  #   R2, computed independently of the partitioning.
  targets::tar_target(
    name = "table_h1_overlap_commonality_check",
    command = validate_hvarpart_commonality_totals(
      data_commonality = data_h1_overlap_commonality,
      data_components = output_h1_overlap_fits |>
        dplyr::filter(is.finite(.data[["total_adjusted_r_squared"]])) |>
        dplyr::mutate(model_profile = "human_overlap") |>
        dplyr::select(
          dplyr::all_of(c(
            "region", "age", "model_profile", "total_adjusted_r_squared"
          ))
        ),
      id_columns = c("region", "age"),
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
        id_columns = c("region", "age"),
        structure_group = "space"
      ) |>
        dplyr::mutate(profile_id = profile_id_h1_overlap, .before = 1L)
    }
  ),
  # Why: Describe how closely the two proxies follow each other across the
  #   records of each unit.
  targets::tar_target(
    name = "table_h1_overlap_correlation",
    command = compute_human_proxy_within_unit_correlation(
      data_units = data_h1_overlap_units,
      unit_columns = c("region", "age"),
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
          human_proxy_overlap__model_status__space_control =
            table_h1_overlap_status,
          human_proxy_overlap__commonality_fractions__space_control =
            table_h1_overlap_commonality,
          human_proxy_overlap__commonality_total_check__space_control =
            table_h1_overlap_commonality_check,
          human_proxy_overlap__fraction_categories__space_control =
            table_h1_overlap_categories,
          human_proxy_overlap__proxy_correlation__space_control =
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
