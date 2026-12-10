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
  # Fingerprint the shared inputs that give windows, settings and record
  # metadata, so that the summary is rebuilt when any of them changes.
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
  # Track the analysis-profile registry as a file, so that adding or changing an
  # overlap profile rebuilds the summary.
  targets::tar_target(
    name = "file_h1_overlap_profiles",
    command = here::here(
      "R", "analyses", "00_profiles", "analysis_profiles.csv"
    ),
    format = "file"
  ),
  # Import the bootstrap settings of the single-proxy runs, so that the overlap
  # intervals are computed the same way as theirs.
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
  # Import the continental group and region of every record, which group the
  # summaries and define the bootstrap strata.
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
  # Resolve every overlap profile to its proxies and single-proxy runs, so that
  # each run store can be found and matched to its single-proxy runs.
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
  # Fingerprint every overlap run store, so that a refitted run rebuilds the
  # summary.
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
  # Fingerprint the single-proxy runs of each pairing and the shared units of
  # the single-proxy outcome table, so that the retention counts and shared sets
  # stay current.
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
  # Import the public tables of every overlap run once; all summaries below read
  # them from here.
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
  # Import the status table of every single-proxy run of the pairings, which is
  # needed to find the records lost by adding the second proxy.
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
  # Import the units estimable for all three main proxies at the SPD buffer (the
  # shared comparison of the single-proxy outcome table), so that the overlap
  # can also be reported on those units.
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
  # Compare every record's overlap status with its single-proxy statuses, to
  # report how many records the extra predictor costs.
  targets::tar_target(
    name = "output_h1_overlap_retention",
    command = diagnose_human_overlap_run_retention(
      data_specifications = data_h1_overlap_specifications,
      list_overlap_results = list_h1_overlap_results,
      list_single_status = list_h1_overlap_single_status,
      data_meta = data_h1_overlap_meta
    )
  ),
  # Count the retained and dropped records by continental group, as reported in
  # the Supplementary Results.
  targets::tar_target(
    name = "table_h1_overlap_retention_summary",
    command = output_h1_overlap_retention[["summary"]]
  ),
  # Attach continental groups, regions and the record set (all estimable
  # records, or those shared by the three main proxies) to the record categories
  # of spatial H1, because the summaries are grouped by them.
  targets::tar_target(
    name = "data_h1_overlap_record_categories",
    command = prepare_human_overlap_record_categories(
      data_specifications = data_h1_overlap_specifications,
      list_overlap_results = list_h1_overlap_results,
      data_meta = data_h1_overlap_meta,
      data_shared_units = data_h1_overlap_shared_units
    )
  ),
  # Summarise the record fractions per continental group and overall, with
  # bootstrap intervals that resample records within regions; this is the
  # reported spatial H1 result.
  targets::tar_target(
    name = "table_h1_overlap_record_summary",
    command = summarise_human_overlap_continental_groups(
      data_categories = data_h1_overlap_record_categories,
      strata_columns = "climatezone",
      n_bootstrap = h1_overlap_config[["n_bootstrap"]],
      seed = h1_overlap_config[["seed"]]
    )
  ),
  # Publish the unit fractions of temporal H1 through time, flagged for the
  # units shared by the three main proxies; the temporal summary is built from
  # them.
  targets::tar_target(
    name = "table_h1_overlap_unit_values",
    command = prepare_human_overlap_unit_values(
      data_specifications = data_h1_overlap_specifications,
      list_overlap_results = list_h1_overlap_results,
      data_shared_units = data_h1_overlap_shared_units
    )
  ),
  # Pool the unit fractions over ages per continental group and overall, for all
  # units and for the shared units, with a moving-block bootstrap of consecutive
  # ages; this is the reported temporal H1 result.
  targets::tar_target(
    name = "table_h1_overlap_slice_summary",
    command = summarise_human_overlap_continental_groups(
      data_categories = prepare_human_overlap_unit_record_sets(
        data_unit_values = table_h1_overlap_unit_values
      ),
      strata_columns = "region",
      order_column = "age",
      block_length = h1_overlap_config[["temporal_block_length"]],
      n_bootstrap = h1_overlap_config[["n_bootstrap"]],
      seed = h1_overlap_config[["seed"]]
    )
  ),
  # Summarise how closely the two proxies follow each other, per continental
  # group and overall, for every run, which is needed to interpret the overlap
  # shares.
  targets::tar_target(
    name = "table_h1_overlap_correlation_summary",
    command = summarise_human_overlap_proxy_correlation(
      list_overlap_results = list_h1_overlap_results,
      data_meta = data_h1_overlap_meta
    )
  ),
  # Record the stores, fingerprints, settings and shared-unit counts behind the
  # summary, so that every reported number can be traced to its inputs.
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
  # Write the summary tables to the overlap summary folder, where the manuscript
  # text and the figure script read them.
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
