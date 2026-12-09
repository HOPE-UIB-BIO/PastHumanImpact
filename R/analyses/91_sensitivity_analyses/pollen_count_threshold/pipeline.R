#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#         Pollen-count threshold sensitivity of H1: retention
#          and the comparison of the canonical and stricter
#                       pollen-count filters
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Defines the comparison graph of the pollen-count threshold sensitivity.
# Run with:
#   R/analyses/91_sensitivity_analyses/pollen_count_threshold/00_run.R
# Sourcing this script only declares targets; it does not execute them.
# Reads the pollen, single-proxy H1 inputs, and square-root SPD run stores
#   of the canonical filter and of the stricter filter; all are read only.
#   Spatial H1 is compared on the records estimable under both filters,
#   temporal H1 is refitted on the common-cohort records retained under
#   both filters and compared on the units estimable in both refits.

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

path_tables <-
  here::here(
    "Outputs", "Tables", "H1", "Sensitivity", "Pollen_count_threshold"
  )

script_pollen <-
  "R/analyses/01_data_preparation/04_pollen/pipeline.R"

path_h1_proxy_scripts <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies"

config_pollen_count_threshold <-
  list(
    canonical_filter_id = "target_150_min_25",
    sensitivity_filter_id = "target_300_min_150",
    # Window coverage as in the retention check of the decision: at least
    #   10 of the 13 ages 2,000-8,000 cal yr BP within a sequence's span.
    window_ages = seq(2000, 8000, by = 500),
    min_window_ages = 10L,
    period_length = 1000,
    # Retention of the stricter filter computed before the rebuild.
    reference_counts = tibble::tibble(
      measure = c("n_sequences", "n_samples", "n_window_sequences"),
      reference = c(1106L, 67535L, 1089L)
    ),
    reproduction_tolerance = 1e-8,
    # Window and SPD column of the predictor value check between filters.
    predictor_check_window_id = "common_cohort_2000_8000",
    predictor_check_spd_column = "spd__spd_buffer"
  )

vec_pollen_count_filter_ids <-
  c(
    config_pollen_count_threshold[["canonical_filter_id"]],
    config_pollen_count_threshold[["sensitivity_filter_id"]]
  )

# - One row per filter and read store; stores are resolved through the
#     contract registry from the script and its profile.
data_pollen_count_stores <-
  tibble::tribble(
    ~pollen_count_filter_id, ~stage, ~script_relative_path, ~script_profile,
    "target_150_min_25", "pollen", script_pollen, "target_150_min_25",
    "target_150_min_25", "inputs", "01_inputs/pipeline.R",
    "target_150_min_25",
    "target_150_min_25", "spatial", "02_time_control/pipeline.R",
    "within_dataset_spd_spd_buffer_common_cohort_time_control",
    "target_150_min_25", "temporal", "03_spatial_control/pipeline.R",
    "time_slice_spd_spd_buffer_common_cohort_spatial_control",
    "target_300_min_150", "pollen", script_pollen, "target_300_min_150",
    "target_300_min_150", "inputs", "01_inputs/pipeline.R",
    "target_300_min_150",
    "target_300_min_150", "spatial", "02_time_control/pipeline.R",
    stringr::str_c(
      "within_dataset_spd_spd_buffer_common_cohort_time_control",
      "_pollen_target_300_min_150"
    ),
    "target_300_min_150", "temporal", "03_spatial_control/pipeline.R",
    stringr::str_c(
      "time_slice_spd_spd_buffer_common_cohort_spatial_control",
      "_pollen_target_300_min_150"
    )
  ) |>
  dplyr::mutate(
    script = dplyr::if_else(
      .data[["stage"]] == "pollen",
      .data[["script_relative_path"]],
      file.path(path_h1_proxy_scripts, .data[["script_relative_path"]])
    ),
    store_relative_path = purrr::map2_chr(
      .x = .data[["script"]],
      .y = .data[["script_profile"]],
      .f = ~ resolve_pipeline_profile_store(
        data_contracts = data_pipeline_contracts,
        script = .x,
        script_profile = .y
      )
    ),
    store = purrr::map_chr(
      .data[["store_relative_path"]],
      ~ resolve_pipeline_store_path(
        data_storage_path = data_storage_path,
        store_relative_path = .x
      )
    )
  ) |>
  dplyr::left_join(
    data_pipeline_contracts |>
      dplyr::select(dplyr::all_of(c("store_relative_path", "runner"))),
    by = dplyr::join_by("store_relative_path")
  )

list_pollen_count_public_targets <-
  list(
    pollen = "data_pollen",
    inputs = c(
      "h1_proxy_config",
      "h1_proxy_response_variables",
      "data_h1_proxy_meta",
      "data_h1_proxy_specifications",
      "data_h1_proxy_common_cohort",
      "data_h1_proxy_record_units",
      "data_h1_proxy_slice_units",
      "data_h1_proxy_slice_climate"
    ),
    spatial = c(
      "table_h1_proxy_status",
      "data_h1_proxy_estimable_units",
      "table_h1_proxy_decision_metric"
    ),
    temporal = c(
      "table_h1_proxy_status",
      "data_h1_proxy_compositions",
      "data_h1_proxy_estimable_units",
      "table_h1_proxy_decision_metric"
    )
  )

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # Why: Fingerprint every read store so a rebuilt upstream store
  #   invalidates the comparison.
  targets::tar_target(
    name = "fingerprint_pollen_count_stores",
    command = purrr::pmap_chr(
      .l = list(
        data_pollen_count_stores[["store"]],
        data_pollen_count_stores[["stage"]],
        data_pollen_count_stores[["runner"]]
      ),
      .f = ~ compute_target_store_fingerprint(
        store = ..1,
        target_names = list_pollen_count_public_targets[[..2]],
        runner = ..3
      )
    ) |>
      rlang::set_names(
        stringr::str_c(
          data_pollen_count_stores[["pollen_count_filter_id"]],
          "__",
          data_pollen_count_stores[["stage"]]
        )
      ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Import the filtered pollen of each filter, kept to the identifiers,
  #   sample ages, and the percentage-only flag used for retention.
  targets::tar_target(
    name = "list_pollen_count_pollen",
    command = {
      fingerprint_pollen_count_stores

      vec_pollen_count_filter_ids |>
        rlang::set_names() |>
        purrr::map(
          .f = ~ {
            data_store <-
              data_pollen_count_stores |>
              dplyr::filter(
                .data[["pollen_count_filter_id"]] == .x,
                .data[["stage"]] == "pollen"
              )

            load_target_store_value(
              store = dplyr::pull(data_store, "store"),
              target_name = "data_pollen",
              runner = dplyr::pull(data_store, "runner")
            ) |>
              dplyr::mutate(
                dataset_id = as.character(.data[["dataset_id"]]),
                levels = purrr::map(
                  .data[["levels"]],
                  ~ dplyr::select(.x, dplyr::all_of(c("sample_id", "age")))
                )
              ) |>
              dplyr::select(
                dplyr::all_of(c("dataset_id", "levels", "pollen_percentage"))
              )
          }
        )
    }
  ),
  # Why: Import the single-proxy H1 inputs and the SPD run results of each
  #   filter once, as one list per filter and stage.
  targets::tar_target(
    name = "list_pollen_count_h1",
    command = {
      fingerprint_pollen_count_stores

      vec_pollen_count_filter_ids |>
        rlang::set_names() |>
        purrr::map(
          .f = ~ {
            filter_id <- .x

            c("inputs", "spatial", "temporal") |>
              rlang::set_names() |>
              purrr::map(
                .f = ~ {
                  data_store <-
                    data_pollen_count_stores |>
                    dplyr::filter(
                      .data[["pollen_count_filter_id"]] == filter_id,
                      .data[["stage"]] == .x
                    )

                  list_pollen_count_public_targets[[.x]] |>
                    rlang::set_names() |>
                    purrr::map(
                      .f = ~ load_target_store_value(
                        store = dplyr::pull(data_store, "store"),
                        target_name = .x,
                        runner = dplyr::pull(data_store, "runner")
                      )
                    )
                }
              )
          }
        )
    }
  ),
  # Why: Use one record metadata table (regions and coordinates) for both
  #   filters; it does not depend on pollen counts.
  targets::tar_target(
    name = "data_pollen_count_meta",
    command = list_pollen_count_h1[[
      config_pollen_count_threshold[["canonical_filter_id"]]
    ]][["inputs"]][["data_h1_proxy_meta"]]
  ),
  # Why: Count retained sequences, samples, percentage-only sequences, and
  #   window coverage by region and period for each filter.
  targets::tar_target(
    name = "output_pollen_count_retention",
    command = list_pollen_count_pollen |>
      purrr::map(
        .f = ~ summarise_pollen_count_retention(
          data_pollen = .x,
          data_meta = data_pollen_count_meta,
          window_ages = config_pollen_count_threshold[["window_ages"]],
          min_window_ages = config_pollen_count_threshold[["min_window_ages"]],
          period_length = config_pollen_count_threshold[["period_length"]]
        )
      )
  ),
  # Why: Publish sequence and sample retention by region with the share of
  #   the canonical filter's counts.
  targets::tar_target(
    name = "table_pollen_count_retention_regions",
    command = {
      data_counts <-
        output_pollen_count_retention |>
        purrr::map(
          .f = ~ dplyr::bind_rows(
            purrr::chuck(.x, "regions"),
            purrr::chuck(.x, "total") |>
              dplyr::mutate(region = "total", .before = 1L)
          )
        ) |>
        dplyr::bind_rows(.id = "pollen_count_filter_id")

      data_counts |>
        dplyr::left_join(
          data_counts |>
            dplyr::filter(
              .data[["pollen_count_filter_id"]] ==
                config_pollen_count_threshold[["canonical_filter_id"]]
            ) |>
            dplyr::select(
              dplyr::all_of(c("region", "n_sequences", "n_samples"))
            ) |>
            dplyr::rename(
              n_sequences_canonical = "n_sequences",
              n_samples_canonical = "n_samples"
            ),
          by = dplyr::join_by("region")
        ) |>
        dplyr::mutate(
          share_sequences_retained =
            .data[["n_sequences"]] / .data[["n_sequences_canonical"]],
          share_samples_retained =
            .data[["n_samples"]] / .data[["n_samples_canonical"]]
        ) |>
        dplyr::select(
          -dplyr::all_of(c("n_sequences_canonical", "n_samples_canonical"))
        )
    }
  ),
  # Why: Publish sample retention by region and period with the share of
  #   the canonical filter's samples.
  targets::tar_target(
    name = "table_pollen_count_retention_periods",
    command = {
      data_counts <-
        output_pollen_count_retention |>
        purrr::map("periods") |>
        dplyr::bind_rows(.id = "pollen_count_filter_id")

      data_counts |>
        dplyr::left_join(
          data_counts |>
            dplyr::filter(
              .data[["pollen_count_filter_id"]] ==
                config_pollen_count_threshold[["canonical_filter_id"]]
            ) |>
            dplyr::select(
              dplyr::all_of(c("region", "period_start", "n_samples"))
            ) |>
            dplyr::rename(n_samples_canonical = "n_samples"),
          by = dplyr::join_by("region", "period_start")
        ) |>
        dplyr::mutate(
          share_samples_retained =
            .data[["n_samples"]] / .data[["n_samples_canonical"]]
        ) |>
        dplyr::select(-dplyr::all_of("n_samples_canonical"))
    }
  ),
  # Why: Reconcile the rebuilt stricter filter with the retention computed
  #   before the rebuild.
  targets::tar_target(
    name = "table_pollen_count_reference_check",
    command = output_pollen_count_retention[[
      config_pollen_count_threshold[["sensitivity_filter_id"]]
    ]][["total"]] |>
      tidyr::pivot_longer(
        cols = dplyr::everything(),
        names_to = "measure",
        values_to = "observed"
      ) |>
      dplyr::inner_join(
        config_pollen_count_threshold[["reference_counts"]],
        by = dplyr::join_by("measure")
      ) |>
      dplyr::mutate(
        matches_reference = .data[["observed"]] == .data[["reference"]]
      )
  ),
  # Why: List the percentage-only sequences of each filter, which the count
  #   filters cannot remove.
  targets::tar_target(
    name = "data_pollen_count_percentage_only",
    command = list_pollen_count_pollen |>
      purrr::map(
        .f = ~ .x |>
          dplyr::filter(.data[["pollen_percentage"]]) |>
          dplyr::select(dplyr::all_of("dataset_id"))
      ) |>
      dplyr::bind_rows(.id = "pollen_count_filter_id")
  ),
  # Why: Bind the estimable spatial H1 record balances of both filters.
  targets::tar_target(
    name = "data_pollen_count_spatial_records",
    command = list_pollen_count_h1 |>
      purrr::map(
        .f = ~ .x[["spatial"]][["data_h1_proxy_estimable_units"]]
      ) |>
      dplyr::bind_rows(.id = "pollen_count_filter_id")
  ),
  # Why: Keep the records estimable under both filters, so the count filter
  #   is the only difference in the spatial comparison.
  targets::tar_target(
    name = "data_pollen_count_spatial_shared",
    command = select_shared_estimable_units(
      data_units = data_pollen_count_spatial_records,
      unit_columns = "dataset_id",
      required_groups = vec_pollen_count_filter_ids,
      group_column = "pollen_count_filter_id"
    )
  ),
  # Why: Define the spatial record sets refitted: the shared records under
  #   each filter, and the stricter filter without percentage-only records.
  targets::tar_target(
    name = "data_pollen_count_spatial_sets",
    command = dplyr::bind_rows(
      data_pollen_count_spatial_records |>
        dplyr::semi_join(
          data_pollen_count_spatial_shared,
          by = dplyr::join_by("dataset_id")
        ) |>
        dplyr::mutate(record_set = "shared_records"),
      data_pollen_count_spatial_records |>
        dplyr::filter(
          .data[["pollen_count_filter_id"]] ==
            config_pollen_count_threshold[["sensitivity_filter_id"]]
        ) |>
        dplyr::anti_join(
          data_pollen_count_percentage_only,
          by = dplyr::join_by("pollen_count_filter_id", "dataset_id")
        ) |>
        dplyr::mutate(record_set = "all_records_without_percentage_only")
    ) |>
      tidyr::nest(
        records = -dplyr::all_of(c("pollen_count_filter_id", "record_set"))
      )
  ),
  # Why: Refit the spatial H1 decision metric (dbMEM-adjusted balance with a
  #   bootstrap interval) on every record set with its filter's settings.
  targets::tar_target(
    name = "data_pollen_count_spatial_metrics",
    command = data_pollen_count_spatial_sets |>
      dplyr::mutate(
        metric = purrr::map2(
          .x = .data[["pollen_count_filter_id"]],
          .y = .data[["records"]],
          .f = ~ {
            list_config <-
              list_pollen_count_h1[[.x]][["inputs"]][["h1_proxy_config"]]

            fit_human_proxy_spatial_decision_metric(
              data_records = .y,
              n_bootstrap = list_config[["n_bootstrap"]],
              seed = list_config[["seed"]],
              permutations = list_config[["permutations"]],
              alpha = list_config[["alpha"]],
              min_unique_locations = list_config[["min_unique_locations"]],
              min_residual_df = list_config[["min_spatial_residual_df"]],
              distance_km = list_config[["spatial_distances_km"]]
            )
          }
        )
      ) |>
      dplyr::select(-dplyr::all_of("records"))
  ),
  # Why: Keep the common-cohort records retained under both filters for the
  #   temporal refits.
  targets::tar_target(
    name = "data_pollen_count_cohort_shared",
    command = tibble::tibble(
      dataset_id = list_pollen_count_h1 |>
        purrr::map(
          .f = ~ .x[["inputs"]][["data_h1_proxy_common_cohort"]] |>
            dplyr::pull("dataset_id")
        ) |>
        purrr::reduce(intersect) |>
        sort()
    )
  ),
  # Why: Define the temporal record sets refitted: the shared cohort under
  #   each filter, the stricter cohort without percentage-only records, and
  #   the full stricter cohort as a reproduction check of the run.
  targets::tar_target(
    name = "data_pollen_count_temporal_sets",
    command = tidyr::expand_grid(
      pollen_count_filter_id = vec_pollen_count_filter_ids,
      record_set = c(
        "shared_records",
        "all_records_without_percentage_only",
        "all_records_reproduction"
      )
    ) |>
      dplyr::filter(
        .data[["record_set"]] == "shared_records" |
          .data[["pollen_count_filter_id"]] ==
            config_pollen_count_threshold[["sensitivity_filter_id"]]
      ) |>
      dplyr::mutate(
        profile_id = purrr::map_chr(
          .data[["pollen_count_filter_id"]],
          ~ data_pollen_count_stores |>
            dplyr::filter(
              .data[["pollen_count_filter_id"]] == .x,
              .data[["stage"]] == "temporal"
            ) |>
            dplyr::pull("script_profile")
        ),
        record_units = purrr::pmap(
          .l = list(
            .data[["pollen_count_filter_id"]],
            .data[["record_set"]],
            .data[["profile_id"]]
          ),
          .f = ~ {
            list_inputs <-
              list_pollen_count_h1[[..1]][["inputs"]]

            window_id <-
              list_inputs[["data_h1_proxy_specifications"]] |>
              dplyr::filter(.data[["model_id"]] == ..3) |>
              dplyr::pull("window_id")

            data_units <-
              list_inputs[["data_h1_proxy_record_units"]] |>
              dplyr::filter(.data[["window_id"]] == .env[["window_id"]])

            data_percentage_only <-
              data_pollen_count_percentage_only |>
              dplyr::filter(.data[["pollen_count_filter_id"]] == ..1)

            res_units <-
              switch(
                ..2,
                shared_records = dplyr::semi_join(
                  data_units,
                  data_pollen_count_cohort_shared,
                  by = dplyr::join_by("dataset_id")
                ),
                all_records_without_percentage_only = dplyr::anti_join(
                  data_units,
                  data_percentage_only,
                  by = dplyr::join_by("dataset_id")
                ),
                all_records_reproduction = data_units
              )

            res_units
          }
        )
      )
  ),
  # Why: Refit temporal H1 on every record set exactly as the time-slice run
  #   does, with climate selected once per unit of that set.
  targets::tar_target(
    name = "output_pollen_count_temporal_refits",
    command = {
      filter_id <-
        dplyr::pull(data_pollen_count_temporal_sets, "pollen_count_filter_id")

      list_inputs <-
        list_pollen_count_h1[[filter_id]][["inputs"]]

      list(
        pollen_count_filter_id = filter_id,
        record_set = dplyr::pull(data_pollen_count_temporal_sets, "record_set"),
        fit = fit_human_proxy_time_slice_models(
          data_record_units = data_pollen_count_temporal_sets[[
            "record_units"
          ]][[1]],
          data_meta = data_pollen_count_meta,
          data_specification = list_inputs[["data_h1_proxy_specifications"]] |>
            dplyr::filter(
              .data[["model_id"]] ==
                dplyr::pull(data_pollen_count_temporal_sets, "profile_id")
            ),
          config = list_inputs[["h1_proxy_config"]],
          response_vars = list_inputs[["h1_proxy_response_variables"]],
          slice_set = dplyr::pull(data_pollen_count_temporal_sets, "record_set")
        )
      )
    },
    pattern = map(data_pollen_count_temporal_sets),
    iteration = "list"
  ),
  # Why: Index the temporal refits by filter and record set.
  targets::tar_target(
    name = "data_pollen_count_temporal_refits",
    command = tibble::tibble(
      pollen_count_filter_id = purrr::map_chr(
        output_pollen_count_temporal_refits,
        "pollen_count_filter_id"
      ),
      record_set = purrr::map_chr(
        output_pollen_count_temporal_refits,
        "record_set"
      ),
      fit = purrr::map(output_pollen_count_temporal_refits, "fit")
    )
  ),
  # Why: Keep the region-by-age units estimable in both shared-cohort
  #   refits, so the count filter is the only difference.
  targets::tar_target(
    name = "data_pollen_count_temporal_shared",
    command = select_shared_estimable_units(
      data_units = data_pollen_count_temporal_refits |>
        dplyr::filter(.data[["record_set"]] == "shared_records") |>
        dplyr::mutate(
          units = purrr::map(.data[["fit"]], "estimable_units")
        ) |>
        dplyr::select(
          dplyr::all_of(c("pollen_count_filter_id", "units"))
        ) |>
        tidyr::unnest(cols = dplyr::all_of("units")),
      unit_columns = c("region", "age"),
      required_groups = vec_pollen_count_filter_ids,
      group_column = "pollen_count_filter_id"
    )
  ),
  # Why: Pool the temporal allocation with its block-bootstrap interval on
  #   the shared units and on the stricter cohort without percentage-only
  #   records.
  targets::tar_target(
    name = "data_pollen_count_temporal_metrics",
    command = data_pollen_count_temporal_refits |>
      dplyr::filter(.data[["record_set"]] != "all_records_reproduction") |>
      dplyr::mutate(
        metric = purrr::pmap(
          .l = list(
            .data[["pollen_count_filter_id"]],
            .data[["record_set"]],
            .data[["fit"]]
          ),
          .f = ~ {
            list_config <-
              list_pollen_count_h1[[..1]][["inputs"]][["h1_proxy_config"]]

            data_compositions <-
              purrr::chuck(..3, "estimable_units")

            if (
              identical(..2, "shared_records")
            ) {
              data_compositions <-
                data_compositions |>
                dplyr::semi_join(
                  data_pollen_count_temporal_shared,
                  by = dplyr::join_by("region", "age")
                )
            }

            summarise_human_proxy_temporal_decision_metric(
              data_composition = data_compositions,
              block_length = list_config[["temporal_block_length"]],
              n_bootstrap = list_config[["n_bootstrap"]],
              seed = list_config[["seed"]]
            )
          }
        )
      ) |>
      dplyr::select(-dplyr::all_of("fit"))
  ),
  # Why: Check that the refit engine reproduces the stricter filter's
  #   time-slice run on its full cohort (compositions and climate sets).
  targets::tar_target(
    name = "table_pollen_count_temporal_reproduction",
    command = {
      filter_id <-
        config_pollen_count_threshold[["sensitivity_filter_id"]]

      list_fit <-
        data_pollen_count_temporal_refits |>
        dplyr::filter(
          .data[["pollen_count_filter_id"]] == filter_id,
          .data[["record_set"]] == "all_records_reproduction"
        ) |>
        dplyr::pull("fit") |>
        purrr::pluck(1)

      data_run <-
        list_pollen_count_h1[[filter_id]][["temporal"]][[
          "data_h1_proxy_compositions"
        ]]

      data_joined <-
        purrr::chuck(list_fit, "compositions") |>
        dplyr::select(
          dplyr::all_of(
            c("region", "age", "predictor", "individual", "allocation")
          )
        ) |>
        dplyr::full_join(
          data_run |>
            dplyr::select(
              dplyr::all_of(
                c("region", "age", "predictor", "individual", "allocation")
              )
            ),
          by = dplyr::join_by("region", "age", "predictor"),
          suffix = c("_refit", "_run")
        )

      data_climate_run <-
        list_pollen_count_h1[[filter_id]][["inputs"]][[
          "data_h1_proxy_slice_climate"
        ]] |>
        dplyr::filter(
          .data[["slice_set"]] ==
            list_pollen_count_h1[[filter_id]][["inputs"]][[
              "h1_proxy_config"
            ]][["common_slice_set"]]
        ) |>
        dplyr::select(dplyr::all_of(c("region", "age", "climate_set")))

      data_climate <-
        purrr::chuck(list_fit, "climate") |>
        dplyr::select(dplyr::all_of(c("region", "age", "climate_set"))) |>
        dplyr::inner_join(
          data_climate_run,
          by = dplyr::join_by("region", "age"),
          suffix = c("_refit", "_run")
        )

      vec_differences <-
        c(
          abs(data_joined[["individual_refit"]] -
            data_joined[["individual_run"]]),
          abs(data_joined[["allocation_refit"]] -
            data_joined[["allocation_run"]])
        )

      tibble::tibble(
        pollen_count_filter_id = filter_id,
        n_rows_refit = nrow(purrr::chuck(list_fit, "compositions")),
        n_rows_run = nrow(data_run),
        n_rows_unmatched = sum(
          is.na(data_joined[["allocation_refit"]]) !=
            is.na(data_joined[["allocation_run"]])
        ),
        max_abs_difference = max(c(0, vec_differences), na.rm = TRUE),
        n_units_climate_compared = nrow(data_climate),
        n_units_climate_identical = sum(
          data_climate[["climate_set_refit"]] ==
            data_climate[["climate_set_run"]]
        )
      ) |>
        dplyr::mutate(
          is_reproduced =
            .data[["n_rows_refit"]] == .data[["n_rows_run"]] &
              .data[["n_rows_unmatched"]] == 0L &
              .data[["max_abs_difference"]] <=
                config_pollen_count_threshold[["reproduction_tolerance"]] &
              .data[["n_units_climate_identical"]] ==
                .data[["n_units_climate_compared"]]
        )
    }
  ),
  # Why: Compare the climate sets selected for the shared cohort under both
  #   filters, which differ only through the pollen-dependent record ages.
  targets::tar_target(
    name = "table_pollen_count_temporal_climate_check",
    command = data_pollen_count_temporal_refits |>
      dplyr::filter(.data[["record_set"]] == "shared_records") |>
      dplyr::mutate(
        climate = purrr::map(
          .data[["fit"]],
          ~ purrr::chuck(.x, "climate") |>
            dplyr::select(dplyr::all_of(c("region", "age", "climate_set")))
        )
      ) |>
      dplyr::select(
        dplyr::all_of(c("pollen_count_filter_id", "climate"))
      ) |>
      tidyr::unnest(cols = dplyr::all_of("climate")) |>
      tidyr::pivot_wider(
        names_from = "pollen_count_filter_id",
        values_from = "climate_set"
      ) |>
      dplyr::mutate(
        is_identical =
          .data[[config_pollen_count_threshold[["canonical_filter_id"]]]] ==
            .data[[config_pollen_count_threshold[["sensitivity_filter_id"]]]]
      )
  ),
  # Why: Check that the climate and SPD values the two runs use are identical
  #   on the record-ages retained under both filters, so the count filter is
  #   the only difference between the runs.
  targets::tar_target(
    name = "table_pollen_count_predictor_check",
    command = summarise_record_unit_predictor_agreement(
      data_reference = list_pollen_count_h1[[
        config_pollen_count_threshold[["canonical_filter_id"]]
      ]][["inputs"]][["data_h1_proxy_record_units"]],
      data_comparison = list_pollen_count_h1[[
        config_pollen_count_threshold[["sensitivity_filter_id"]]
      ]][["inputs"]][["data_h1_proxy_record_units"]],
      value_columns = c(
        list_pollen_count_h1[[
          config_pollen_count_threshold[["canonical_filter_id"]]
        ]][["inputs"]][["h1_proxy_config"]][["climate_candidates"]],
        config_pollen_count_threshold[["predictor_check_spd_column"]]
      ),
      window_ids = config_pollen_count_threshold[[
        "predictor_check_window_id"
      ]]
    ) |>
      dplyr::mutate(
        variable_group = dplyr::if_else(
          .data[["variable"]] ==
            config_pollen_count_threshold[["predictor_check_spd_column"]],
          "spd",
          "climate"
        ),
        .before = 1L
      )
  ),
  # Why: Publish the region-by-age units of every run and refit with their
  #   record counts and whether each unit was estimable.
  targets::tar_target(
    name = "table_pollen_count_temporal_units",
    command = dplyr::bind_rows(
      list_pollen_count_h1 |>
        purrr::map(
          .f = ~ {
            list_inputs <-
              .x[["inputs"]]

            data_estimable <-
              .x[["temporal"]][["data_h1_proxy_estimable_units"]] |>
              dplyr::distinct(.data[["region"]], .data[["age"]]) |>
              dplyr::mutate(is_estimable = TRUE)

            list_inputs[["data_h1_proxy_slice_units"]] |>
              dplyr::filter(
                .data[["slice_set"]] ==
                  list_inputs[["h1_proxy_config"]][["common_slice_set"]],
                .data[["age"]] >=
                  min(config_pollen_count_threshold[["window_ages"]]),
                .data[["age"]] <=
                  max(config_pollen_count_threshold[["window_ages"]])
              ) |>
              dplyr::select(dplyr::all_of(c("region", "age", "n_samples"))) |>
              dplyr::left_join(
                data_estimable,
                by = dplyr::join_by("region", "age")
              )
          }
        ) |>
        dplyr::bind_rows(.id = "pollen_count_filter_id") |>
        dplyr::mutate(record_set = "all_records"),
      data_pollen_count_temporal_refits |>
        dplyr::mutate(
          units = purrr::map(
            .data[["fit"]],
            ~ purrr::chuck(.x, "units") |>
              dplyr::select(
                dplyr::all_of(c("region", "age", "n_samples"))
              ) |>
              dplyr::left_join(
                purrr::chuck(.x, "estimable_units") |>
                  dplyr::distinct(.data[["region"]], .data[["age"]]) |>
                  dplyr::mutate(is_estimable = TRUE),
                by = dplyr::join_by("region", "age")
              )
          )
        ) |>
        dplyr::select(
          dplyr::all_of(c("pollen_count_filter_id", "record_set", "units"))
        ) |>
        tidyr::unnest(cols = dplyr::all_of("units"))
    ) |>
      dplyr::mutate(
        is_estimable = dplyr::coalesce(.data[["is_estimable"]], FALSE)
      ) |>
      dplyr::relocate(
        dplyr::all_of(c("pollen_count_filter_id", "record_set"))
      )
  ),
  # Why: Publish record retention by region for the common cohort and the
  #   estimable spatial H1 records, per filter and shared by both.
  targets::tar_target(
    name = "table_pollen_count_h1_records",
    command = {
      data_sets <-
        dplyr::bind_rows(
          list_pollen_count_h1 |>
            purrr::map(
              .f = ~ .x[["inputs"]][["data_h1_proxy_common_cohort"]] |>
                dplyr::select(dplyr::all_of("dataset_id"))
            ) |>
            dplyr::bind_rows(.id = "pollen_count_filter_id") |>
            dplyr::mutate(record_set = "common_cohort"),
          data_pollen_count_spatial_records |>
            dplyr::select(
              dplyr::all_of(c("pollen_count_filter_id", "dataset_id"))
            ) |>
            dplyr::mutate(record_set = "spatial_estimable"),
          data_pollen_count_cohort_shared |>
            dplyr::mutate(
              pollen_count_filter_id = "both",
              record_set = "common_cohort"
            ),
          data_pollen_count_spatial_shared |>
            dplyr::mutate(
              pollen_count_filter_id = "both",
              record_set = "spatial_estimable"
            )
        ) |>
        dplyr::left_join(
          data_pollen_count_meta |>
            dplyr::select(dplyr::all_of(c("dataset_id", "region"))),
          by = dplyr::join_by("dataset_id")
        )

      dplyr::bind_rows(
        data_sets |>
          dplyr::count(
            .data[["record_set"]],
            .data[["pollen_count_filter_id"]],
            .data[["region"]],
            name = "n_records"
          ),
        data_sets |>
          dplyr::count(
            .data[["record_set"]],
            .data[["pollen_count_filter_id"]],
            name = "n_records"
          ) |>
          dplyr::mutate(region = "total")
      ) |>
        dplyr::arrange(
          .data[["record_set"]],
          .data[["pollen_count_filter_id"]],
          .data[["region"]]
        )
    }
  ),
  # Why: Publish the model status counts of both spatial H1 runs, which
  #   explain records that are retained but not estimable.
  targets::tar_target(
    name = "table_pollen_count_spatial_status",
    command = list_pollen_count_h1 |>
      purrr::map(
        .f = ~ .x[["spatial"]][["table_h1_proxy_status"]]
      ) |>
      dplyr::bind_rows(.id = "pollen_count_filter_id") |>
      dplyr::count(
        .data[["pollen_count_filter_id"]],
        .data[["status"]],
        name = "n_records"
      )
  ),
  # Why: Assemble every decision metric in one long table: each run on all
  #   its records, and the refits on shared records and without
  #   percentage-only records.
  targets::tar_target(
    name = "table_pollen_count_metrics",
    command = dplyr::bind_rows(
      list_pollen_count_h1 |>
        purrr::map(
          .f = ~ dplyr::bind_rows(
            .x[["spatial"]][["table_h1_proxy_decision_metric"]],
            .x[["temporal"]][["table_h1_proxy_decision_metric"]]
          )
        ) |>
        dplyr::bind_rows(.id = "pollen_count_filter_id") |>
        dplyr::mutate(record_set = "all_records"),
      data_pollen_count_spatial_metrics |>
        dplyr::mutate(
          metric = purrr::map(.data[["metric"]], "metric"),
          analysis = "spatial_h1"
        ) |>
        tidyr::unnest(cols = dplyr::all_of("metric")),
      data_pollen_count_temporal_metrics |>
        dplyr::mutate(
          metric = purrr::map(.data[["metric"]], "metric"),
          analysis = "temporal_h1"
        ) |>
        tidyr::unnest(cols = dplyr::all_of("metric"))
    ) |>
      dplyr::mutate(
        estimate = dplyr::coalesce(
          .data[["adjusted_balance"]],
          .data[["pooled_difference"]]
        ),
        n_units = dplyr::coalesce(.data[["n_records"]], .data[["n_units"]]),
        n_human_greater = dplyr::coalesce(
          .data[["n_human_dominant"]],
          .data[["n_human_greater"]]
        ),
        share_human_greater = .data[["n_human_greater"]] / .data[["n_units"]]
      ) |>
      dplyr::select(
        dplyr::all_of(
          c(
            "analysis", "record_set", "pollen_count_filter_id", "profile",
            "estimate", "lwr_95", "upr_95", "n_units", "n_human_greater",
            "share_human_greater", "mean_difference"
          )
        )
      ) |>
      dplyr::arrange(
        .data[["analysis"]],
        .data[["record_set"]],
        .data[["profile"]],
        .data[["pollen_count_filter_id"]]
      )
  ),
  # Why: Classify every metric (human, climate, or no clear dominance) and
  #   flag rows whose class differs between the filters.
  targets::tar_target(
    name = "output_pollen_count_outcome_table",
    command = summarise_human_proxy_outcome_table(
      data_metrics = table_pollen_count_metrics,
      headline_profile = "zero_truncated",
      row_columns = c("analysis", "record_set"),
      table_columns = "pollen_count_filter_id",
      group_columns = c("analysis", "record_set")
    )
  ),
  # Why: Export every comparison table under stable file names.
  targets::tar_target(
    name = "files_pollen_count_tables",
    command = {
      list_tables <-
        list(
          pollen_count__retention_regions =
            table_pollen_count_retention_regions,
          pollen_count__retention_periods =
            table_pollen_count_retention_periods,
          pollen_count__reference_check = table_pollen_count_reference_check,
          pollen_count__percentage_only = data_pollen_count_percentage_only,
          pollen_count__h1_records = table_pollen_count_h1_records,
          pollen_count__spatial_status = table_pollen_count_spatial_status,
          pollen_count__temporal_units = table_pollen_count_temporal_units,
          pollen_count__decision_metrics = table_pollen_count_metrics,
          pollen_count__outcome_summary =
            output_pollen_count_outcome_table[["summary"]],
          pollen_count__outcome_table =
            output_pollen_count_outcome_table[["table"]],
          pollen_count__spatial_balance_estimates =
            data_pollen_count_spatial_metrics |>
              dplyr::mutate(
                metric = purrr::map(.data[["metric"]], "estimates")
              ) |>
              tidyr::unnest(cols = dplyr::all_of("metric")),
          pollen_count__temporal_unit_contributions =
            data_pollen_count_temporal_metrics |>
              dplyr::mutate(
                metric = purrr::map(.data[["metric"]], "units")
              ) |>
              tidyr::unnest(cols = dplyr::all_of("metric")),
          pollen_count__temporal_reproduction =
            table_pollen_count_temporal_reproduction,
          pollen_count__temporal_climate_check =
            table_pollen_count_temporal_climate_check,
          pollen_count__predictor_check =
            table_pollen_count_predictor_check
        )

      vec_paths <-
        file.path(path_tables, stringr::str_c(names(list_tables), ".csv")) |>
        rlang::set_names(names(list_tables))

      save_collinearity_managed_hvarpart_tables(list_tables, vec_paths)
    },
    format = "file"
  )
)
