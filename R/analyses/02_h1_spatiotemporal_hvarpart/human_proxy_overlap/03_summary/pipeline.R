#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#      Summary of the demography and land-use overlap runs:
#      retained records, continental-group fractions, and
#                   proxy correlations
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
  # Why: Import the continental group and region of every record, the
  #   bootstrap strata.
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
        .f = ~ {
          store_overlap <-
            resolve_pipeline_store_path(
              data_storage_path = data_storage_path,
              store_relative_path = file.path(
                "analyses_h1", "human_proxy_overlap", .x
              )
            )

          vec_overlap_public_targets |>
            rlang::set_names() |>
            purrr::map(
              .f = ~ load_target_store_value(
                store = store_overlap,
                target_name = .x,
                runner = runner_overlap
              )
            )
        }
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
    command = diagnose_human_overlap_run_retention(
      data_specifications = data_h1_overlap_specifications,
      list_overlap_results = list_h1_overlap_results,
      list_single_status = list_h1_overlap_single_status,
      data_meta = data_h1_overlap_meta
    )
  ),
  # Why: Publish the count of retained and dropped records by continental
  #   group.
  targets::tar_target(
    name = "table_h1_overlap_retention_summary",
    command = output_h1_overlap_retention[["summary"]]
  ),
  # Why: Attach continental groups, regions, and the record subset to the
  #   record categories of spatial H1: all estimable records, and those
  #   shared by the three main proxies.
  targets::tar_target(
    name = "data_h1_overlap_record_categories",
    command = prepare_human_overlap_record_categories(
      data_specifications = data_h1_overlap_specifications,
      list_overlap_results = list_h1_overlap_results,
      data_meta = data_h1_overlap_meta,
      data_shared_units = data_h1_overlap_shared_units
    )
  ),
  # Why: Summarise the record fractions per continental group and overall,
  #   with bootstrap intervals resampling records within regions.
  targets::tar_target(
    name = "table_h1_overlap_record_summary",
    command = summarise_human_overlap_continental_groups(
      data_categories = data_h1_overlap_record_categories,
      strata_columns = "climatezone",
      n_bootstrap = h1_overlap_config[["n_bootstrap"]],
      seed = h1_overlap_config[["seed"]]
    )
  ),
  # Why: Publish the unit fractions of temporal H1 through time, flagged for
  #   the units shared by the three main proxies.
  targets::tar_target(
    name = "table_h1_overlap_unit_values",
    command = prepare_human_overlap_unit_values(
      data_specifications = data_h1_overlap_specifications,
      list_overlap_results = list_h1_overlap_results,
      data_shared_units = data_h1_overlap_shared_units
    )
  ),
  # Why: Pool the unit fractions over ages per continental group and
  #   overall, with a moving-block bootstrap of consecutive ages within
  #   continental groups.
  targets::tar_target(
    name = "table_h1_overlap_slice_summary",
    command = summarise_human_overlap_continental_groups(
      data_categories = dplyr::bind_rows(
        all_estimable = table_h1_overlap_unit_values,
        main_shared = dplyr::filter(
          table_h1_overlap_unit_values,
          .data[["is_main_shared_unit"]]
        ),
        .id = "record_set"
      ),
      strata_columns = "region",
      order_column = "age",
      block_length = h1_overlap_config[["temporal_block_length"]],
      n_bootstrap = h1_overlap_config[["n_bootstrap"]],
      seed = h1_overlap_config[["seed"]]
    )
  ),
  # Why: Summarise how closely the two proxies follow each other, per
  #   continental group and overall, for every run.
  targets::tar_target(
    name = "table_h1_overlap_correlation_summary",
    command = summarise_human_overlap_proxy_correlation(
      list_overlap_results = list_h1_overlap_results,
      data_meta = data_h1_overlap_meta
    )
  ),
  # Why: Record the stores, fingerprints, settings, and shared-unit counts
  #   behind the summary.
  targets::tar_target(
    name = "table_h1_overlap_provenance",
    command = build_human_overlap_provenance(
      fingerprint_runs = fingerprint_h1_overlap_runs,
      fingerprint_single_runs = fingerprint_h1_overlap_single_runs,
      fingerprint_inputs = fingerprint_h1_overlap_inputs,
      config = h1_overlap_config,
      data_shared_units = data_h1_overlap_shared_units
    )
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
          human_proxy_overlap__continental_group_summary__time_control =
            table_h1_overlap_record_summary,
          human_proxy_overlap__continental_group_age_values__space_control =
            table_h1_overlap_unit_values,
          human_proxy_overlap__continental_group_summary__space_control =
            table_h1_overlap_slice_summary,
          human_proxy_overlap__proxy_correlation_summary =
            table_h1_overlap_correlation_summary,
          human_proxy_overlap__summary__provenance =
            table_h1_overlap_provenance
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
