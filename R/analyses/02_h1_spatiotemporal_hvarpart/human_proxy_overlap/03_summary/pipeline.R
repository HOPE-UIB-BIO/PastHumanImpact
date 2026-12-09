#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#      Summary of the demography and land-use overlap runs:
#      retained records, regional fractions, and proxy
#                      correlations
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Defines the summary graph of the demography and land-use overlap runs.
# Run with:
#   R/analyses/02_h1_spatiotemporal_hvarpart/human_proxy_overlap/00_run.R
# Sourcing this script only declares targets; it does not execute them.
# Reads the overlap run stores (analyses_h1/human_proxy_overlap/<profile_id>),
#   the shared single-proxy inputs store, the single-proxy run stores, and the
#   single-proxy outcomes store; all are read only.

#----------------------------------------------------------#
# 0. Configure pipeline -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

store_inputs <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_inputs"
  )

store_single_outcomes <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_outcomes"
  )

runner_single_proxies <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R"

runner_overlap <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxy_overlap/00_run.R"

path_tables <-
  here::here("Outputs", "Tables", "H1", "Proxies", "Overlap", "Summary")

vec_overlap_public_targets <-
  c(
    "table_h1_overlap_status",
    "table_h1_overlap_categories",
    "table_h1_overlap_correlation"
  )

# The shared subset repeats the main comparison of the single-proxy outcome
#   table: units estimable for SPD, KK10, and HYDE land use at the SPD buffer
#   in the common cohort.
shared_units_support <- "spd_buffer"

shared_units_window <- "common_cohort"

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # Why: Fingerprint the shared inputs used for windows, settings, and
  #   record metadata.
  targets::tar_target(
    name = "fingerprint_h1_overlap_inputs",
    command = compute_target_store_fingerprint(
      store = store_inputs,
      target_names = c(
        "data_h1_proxy_windows",
        "h1_proxy_config",
        "data_h1_proxy_meta"
      ),
      runner = runner_single_proxies
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Track the profile registry so new or changed profiles rerun.
  targets::tar_target(
    name = "file_h1_overlap_profiles",
    command = here::here(
      "R", "analyses", "00_profiles", "analysis_profiles.csv"
    ),
    format = "file"
  ),
  # Why: Import the bootstrap settings of the single-proxy runs.
  targets::tar_target(
    name = "h1_overlap_config",
    command = {
      fingerprint_h1_overlap_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "h1_proxy_config",
        runner = runner_single_proxies
      )
    }
  ),
  # Why: Import record regions and climate zones, the bootstrap strata.
  targets::tar_target(
    name = "data_h1_overlap_meta",
    command = {
      fingerprint_h1_overlap_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_meta",
        runner = runner_single_proxies
      ) |>
        dplyr::select(dplyr::all_of(c("dataset_id", "region", "climatezone")))
    }
  ),
  # Why: Resolve every overlap profile to its proxies and single-proxy runs.
  targets::tar_target(
    name = "data_h1_overlap_specifications",
    command = {
      fingerprint_h1_overlap_inputs

      build_human_overlap_specifications(
        data_profiles = load_analysis_profiles(file_h1_overlap_profiles),
        data_windows = load_target_store_value(
          store = store_inputs,
          target_name = "data_h1_proxy_windows",
          runner = runner_single_proxies
        )
      )
    }
  ),
  # Why: Fingerprint every overlap run store so a refitted run invalidates
  #   the summary.
  targets::tar_target(
    name = "fingerprint_h1_overlap_runs",
    command = data_h1_overlap_specifications |>
      dplyr::pull("model_id") |>
      rlang::set_names() |>
      purrr::map_chr(
        .f = ~ compute_target_store_fingerprint(
          store = resolve_pipeline_store_path(
            data_storage_path = data_storage_path,
            store_relative_path = file.path(
              "analyses_h1", "human_proxy_overlap", .x
            )
          ),
          target_names = vec_overlap_public_targets,
          runner = runner_overlap
        )
      ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Fingerprint the single-proxy runs of each pairing and the shared
  #   units of the single-proxy outcome table.
  targets::tar_target(
    name = "fingerprint_h1_overlap_single_runs",
    command = {
      vec_profiles <-
        c(
          dplyr::pull(data_h1_overlap_specifications, "demography_profile_id"),
          dplyr::pull(data_h1_overlap_specifications, "land_use_profile_id")
        ) |>
        unique() |>
        sort() |>
        rlang::set_names()

      c(
        purrr::map_chr(
          vec_profiles,
          .f = ~ compute_target_store_fingerprint(
            store = resolve_pipeline_store_path(
              data_storage_path = data_storage_path,
              store_relative_path = file.path("analyses_h1", .x)
            ),
            target_names = "table_h1_proxy_status",
            runner = runner_single_proxies
          )
        ),
        outcomes = compute_target_store_fingerprint(
          store = store_single_outcomes,
          target_names = "table_h1_proxy_comparison_units",
          runner = runner_single_proxies
        )
      )
    },
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Import the public tables of every overlap run once.
  targets::tar_target(
    name = "list_h1_overlap_results",
    command = names(fingerprint_h1_overlap_runs) |>
      rlang::set_names() |>
      purrr::map(
        .f = ~ purrr::map(
          rlang::set_names(vec_overlap_public_targets),
          .f = load_target_store_value,
          store = resolve_pipeline_store_path(
            data_storage_path = data_storage_path,
            store_relative_path = file.path(
              "analyses_h1", "human_proxy_overlap", .x
            )
          ),
          runner = runner_overlap
        )
      )
  ),
  # Why: Import the status table of every single-proxy run of the pairings.
  targets::tar_target(
    name = "list_h1_overlap_single_status",
    command = names(fingerprint_h1_overlap_single_runs) |>
      setdiff("outcomes") |>
      rlang::set_names() |>
      purrr::map(
        .f = ~ load_target_store_value(
          store = resolve_pipeline_store_path(
            data_storage_path = data_storage_path,
            store_relative_path = file.path("analyses_h1", .x)
          ),
          target_name = "table_h1_proxy_status",
          runner = runner_single_proxies
        )
      )
  ),
  # Why: Import the units estimable for all three main proxies at the SPD
  #   buffer (the shared comparison of the single-proxy outcome table).
  targets::tar_target(
    name = "data_h1_overlap_shared_units",
    command = {
      fingerprint_h1_overlap_single_runs

      load_target_store_value(
        store = store_single_outcomes,
        target_name = "table_h1_proxy_comparison_units",
        runner = runner_single_proxies
      ) |>
        dplyr::filter(
          .data[["gridded_support"]] == shared_units_support,
          .data[["age_window"]] == shared_units_window
        )
    }
  ),
  # Why: Compare every record's overlap status with its single-proxy
  #   statuses to report the records dropped by the extra predictor.
  targets::tar_target(
    name = "output_h1_overlap_retention",
    command = {
      data_record_specs <-
        data_h1_overlap_specifications |>
        dplyr::filter(.data[["analytical_unit"]] == "within_dataset")

      data_single_status <-
        data_record_specs |>
        dplyr::select(
          dplyr::all_of(c(
            "model_id", "demography_profile_id", "land_use_profile_id"
          ))
        ) |>
        tidyr::pivot_longer(
          cols = dplyr::all_of(c(
            "demography_profile_id", "land_use_profile_id"
          )),
          names_to = "proxy_role",
          values_to = "single_profile_id"
        ) |>
        dplyr::mutate(
          proxy_role = stringr::str_remove(
            .data[["proxy_role"]],
            "_profile_id$"
          ),
          status_table = purrr::map(
            .data[["single_profile_id"]],
            ~ list_h1_overlap_single_status[[.x]] |>
              dplyr::select(dplyr::all_of(c("dataset_id", "status")))
          )
        ) |>
        tidyr::unnest("status_table") |>
        dplyr::rename(profile_id = "model_id") |>
        dplyr::select(
          dplyr::all_of(c("profile_id", "proxy_role", "dataset_id", "status"))
        )

      diagnose_human_overlap_record_retention(
        data_overlap_status = list_h1_overlap_results[
          dplyr::pull(data_record_specs, "model_id")
        ] |>
          purrr::map("table_h1_overlap_status") |>
          dplyr::bind_rows() |>
          dplyr::select(dplyr::all_of(c("profile_id", "dataset_id", "status"))),
        data_single_status = data_single_status,
        data_meta = data_h1_overlap_meta
      )
    }
  ),
  # Why: Publish the count of retained and dropped records by region.
  targets::tar_target(
    name = "table_h1_overlap_retention_summary",
    command = output_h1_overlap_retention[["summary"]]
  ),
  # Why: Attach regions, climate zones, and the record subset to the record
  #   categories of spatial H1: all estimable records, and those shared by
  #   the three main proxies.
  targets::tar_target(
    name = "data_h1_overlap_record_categories",
    command = {
      vec_record_profiles <-
        data_h1_overlap_specifications |>
        dplyr::filter(.data[["analytical_unit"]] == "within_dataset") |>
        dplyr::pull("model_id")

      data_categories <-
        list_h1_overlap_results[vec_record_profiles] |>
        purrr::map("table_h1_overlap_categories") |>
        dplyr::bind_rows() |>
        dplyr::left_join(
          data_h1_overlap_meta,
          by = dplyr::join_by("dataset_id"),
          relationship = "many-to-one"
        )

      data_shared <-
        data_h1_overlap_shared_units |>
        dplyr::filter(.data[["analysis"]] == "spatial_h1") |>
        dplyr::distinct(.data[["dataset_id"]])

      dplyr::bind_rows(
        all_estimable = data_categories,
        main_shared = data_categories |>
          dplyr::semi_join(
            data_shared,
            by = dplyr::join_by("dataset_id")
          ),
        .id = "record_set"
      )
    }
  ),
  # Why: Summarise the record fractions per continental region and overall,
  #   with bootstrap intervals resampling records within climate zones.
  targets::tar_target(
    name = "table_h1_overlap_record_summary",
    command = dplyr::bind_rows(
      summarise_human_overlap_fractions(
        data_categories = data_h1_overlap_record_categories,
        group_columns = c("profile_id", "record_set", "region"),
        strata_columns = "climatezone",
        n_bootstrap = h1_overlap_config[["n_bootstrap"]],
        seed = h1_overlap_config[["seed"]]
      ),
      summarise_human_overlap_fractions(
        data_categories = data_h1_overlap_record_categories |>
          dplyr::mutate(stratum = .data[["region"]], region = "all"),
        group_columns = c("profile_id", "record_set", "region"),
        strata_columns = c("stratum", "climatezone"),
        n_bootstrap = h1_overlap_config[["n_bootstrap"]],
        seed = h1_overlap_config[["seed"]]
      )
    )
  ),
  # Why: Publish the unit fractions of temporal H1 through time, flagged for
  #   the units shared by the three main proxies.
  targets::tar_target(
    name = "table_h1_overlap_unit_values",
    command = {
      vec_slice_profiles <-
        data_h1_overlap_specifications |>
        dplyr::filter(.data[["analytical_unit"]] == "time_slice") |>
        dplyr::pull("model_id")

      data_shared <-
        data_h1_overlap_shared_units |>
        dplyr::filter(.data[["analysis"]] == "temporal_h1") |>
        dplyr::distinct(.data[["region"]], .data[["age"]]) |>
        dplyr::mutate(is_main_shared_unit = TRUE)

      list_h1_overlap_results[vec_slice_profiles] |>
        purrr::map("table_h1_overlap_categories") |>
        dplyr::bind_rows() |>
        dplyr::left_join(
          data_shared,
          by = dplyr::join_by("region", "age"),
          relationship = "many-to-one"
        ) |>
        dplyr::mutate(
          is_main_shared_unit = dplyr::coalesce(
            .data[["is_main_shared_unit"]],
            FALSE
          )
        )
    }
  ),
  # Why: Pool the unit fractions over ages per region and overall, with a
  #   moving-block bootstrap of consecutive ages within regions.
  targets::tar_target(
    name = "table_h1_overlap_slice_summary",
    command = {
      data_units <-
        dplyr::bind_rows(
          all_estimable = table_h1_overlap_unit_values,
          main_shared = table_h1_overlap_unit_values |>
            dplyr::filter(.data[["is_main_shared_unit"]]),
          .id = "record_set"
        )

      dplyr::bind_rows(
        summarise_human_overlap_fractions(
          data_categories = data_units,
          group_columns = c("profile_id", "record_set", "region"),
          strata_columns = "region",
          order_column = "age",
          block_length = h1_overlap_config[["temporal_block_length"]],
          n_bootstrap = h1_overlap_config[["n_bootstrap"]],
          seed = h1_overlap_config[["seed"]]
        ),
        summarise_human_overlap_fractions(
          data_categories = data_units |>
            dplyr::mutate(stratum = .data[["region"]], region = "all"),
          group_columns = c("profile_id", "record_set", "region"),
          strata_columns = "stratum",
          order_column = "age",
          block_length = h1_overlap_config[["temporal_block_length"]],
          n_bootstrap = h1_overlap_config[["n_bootstrap"]],
          seed = h1_overlap_config[["seed"]]
        )
      )
    }
  ),
  # Why: Summarise how closely the two proxies follow each other, per region
  #   and overall, for every run.
  targets::tar_target(
    name = "table_h1_overlap_correlation_summary",
    command = {
      data_correlation <-
        list_h1_overlap_results |>
        purrr::map("table_h1_overlap_correlation") |>
        purrr::map(
          ~ dplyr::select(
            .x,
            dplyr::any_of(c(
              "profile_id", "dataset_id", "region", "correlation"
            ))
          )
        ) |>
        dplyr::bind_rows() |>
        dplyr::left_join(
          data_h1_overlap_meta |>
            dplyr::select(dplyr::all_of(c("dataset_id", "region"))) |>
            dplyr::rename(region_record = "region"),
          by = dplyr::join_by("dataset_id"),
          relationship = "many-to-one"
        ) |>
        dplyr::mutate(
          region = dplyr::coalesce(
            .data[["region"]],
            .data[["region_record"]]
          )
        )

      dplyr::bind_rows(
        data_correlation,
        data_correlation |>
          dplyr::mutate(region = "all")
      ) |>
        dplyr::summarise(
          n_units = dplyr::n(),
          n_defined = sum(is.finite(.data[["correlation"]])),
          median = stats::median(.data[["correlation"]], na.rm = TRUE),
          lwr_50 = stats::quantile(
            .data[["correlation"]],
            probs = 0.25,
            na.rm = TRUE,
            names = FALSE
          ),
          upr_50 = stats::quantile(
            .data[["correlation"]],
            probs = 0.75,
            na.rm = TRUE,
            names = FALSE
          ),
          .by = dplyr::all_of(c("profile_id", "region"))
        )
    }
  ),
  # Why: Record the stores, fingerprints, settings, and shared-unit counts
  #   behind the summary.
  targets::tar_target(
    name = "table_h1_overlap_provenance",
    command = {
      vec_shared_counts <-
        data_h1_overlap_shared_units |>
        dplyr::count(.data[["analysis"]]) |>
        tibble::deframe()

      tibble::tibble(
        item = c(
          names(fingerprint_h1_overlap_runs),
          names(fingerprint_h1_overlap_single_runs),
          "inputs", "n_bootstrap", "seed", "temporal_block_length",
          stringr::str_c("n_shared_units_", names(vec_shared_counts))
        ),
        role = c(
          rep("overlap_run", length(fingerprint_h1_overlap_runs)),
          rep("single_proxy_run", length(fingerprint_h1_overlap_single_runs)),
          "single_proxy_inputs", "setting", "setting", "setting",
          rep("shared_units", length(vec_shared_counts))
        ),
        value = c(
          unname(fingerprint_h1_overlap_runs),
          unname(fingerprint_h1_overlap_single_runs),
          fingerprint_h1_overlap_inputs,
          as.character(h1_overlap_config[["n_bootstrap"]]),
          as.character(h1_overlap_config[["seed"]]),
          as.character(h1_overlap_config[["temporal_block_length"]]),
          as.character(vec_shared_counts)
        )
      )
    }
  ),
  # Why: Export the summary tables to the overlap summary folder.
  targets::tar_target(
    name = "files_h1_overlap_summary_tables",
    command = {
      list_tables <-
        list(
          human_proxy_overlap__record_retention__time_control =
            output_h1_overlap_retention[["records"]],
          human_proxy_overlap__record_retention_summary__time_control =
            table_h1_overlap_retention_summary,
          human_proxy_overlap__region_summary__time_control =
            table_h1_overlap_record_summary,
          human_proxy_overlap__region_age_values__space_control =
            table_h1_overlap_unit_values,
          human_proxy_overlap__region_summary__space_control =
            table_h1_overlap_slice_summary,
          human_proxy_overlap__proxy_correlation_summary =
            table_h1_overlap_correlation_summary,
          human_proxy_overlap__summary__provenance =
            table_h1_overlap_provenance
        )

      vec_paths <-
        file.path(path_tables, stringr::str_c(names(list_tables), ".csv")) |>
        rlang::set_names(names(list_tables))

      save_collinearity_managed_hvarpart_tables(list_tables, vec_paths)
    },
    format = "file"
  )
)
