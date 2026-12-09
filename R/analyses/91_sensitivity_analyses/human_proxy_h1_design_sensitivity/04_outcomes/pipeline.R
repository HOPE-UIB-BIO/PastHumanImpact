#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#       Single-proxy H1 design sensitivities: decision
#        metrics, outcome classes, and changes against the
#                     reference single-proxy runs
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Defines the outcomes of the single-proxy H1 design sensitivities.
# Run with:
#   R/analyses/91_sensitivity_analyses/human_proxy_h1_design_sensitivity/00_run.R
# Sourcing this script only declares targets; it does not execute them.
# Reads every design-sensitivity run store and, read only, the public
#   outcome metrics of the reference single-proxy runs
#   (analyses_h1/human_proxy_outcomes). Besides the new runs, the change
#   table reports two sensitivities that the reference runs already contain:
#   the 50 km support of KK10 and HYDE 3.5 land use, and the native-window
#   extension.

#----------------------------------------------------------#
# 0. Configure pipeline -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

store_inputs <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path =
      "sensitivity_analyses/human_proxy_h1_design_sensitivity/inputs"
  )

runner_design_sensitivity <-
  stringr::str_c(
    "R/analyses/91_sensitivity_analyses/",
    "human_proxy_h1_design_sensitivity/00_run.R"
  )

store_reference_outcomes <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_outcomes"
  )

runner_reference <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R"

path_tables <-
  here::here(
    "Outputs", "Tables", "H1", "Sensitivity",
    "Human_proxy_h1_design_sensitivity", "Outcomes"
  )

vec_run_public_targets <-
  c(
    "table_h1_proxy_status",
    "data_h1_proxy_run_units",
    "table_h1_proxy_climate_used",
    "data_h1_proxy_estimable_units",
    "table_h1_proxy_decision_metric"
  )

config_h1_design_outcomes <-
  list(
    main_proxies = c("spd", "kk10", "hyde_3_5_land_use"),
    headline_profile = "zero_truncated",
    metric_keys = c(
      "analysis",
      "human_proxy",
      "age_window",
      "record_set",
      "profile"
    ),
    # Decision-record cells: main window on the records shared by the three
    #   proxies, extension on all records of the run.
    decision_cells = tibble::tribble(
      ~age_window, ~record_set,
      "common_cohort", "shared_records",
      "native", "all_records"
    ),
    # The fixed-floor log variant runs HYDE 3.5 land use only; its
    #   comparisons on shared units take SPD and KK10 from the half-minimum
    #   log runs, whose constants it keeps (decided by O. Mottl on
    #   2026-12-08).
    borrowed_runs = tibble::tribble(
      ~design_variant, ~source_variant, ~human_proxy,
      "proxy_log_hyde_fixed_floor", "proxy_log_half_min_positive", "spd",
      "proxy_log_hyde_fixed_floor", "proxy_log_half_min_positive", "kk10"
    )
  )

# Rows that are computed but not reported as results, decided by
#   O. Mottl on 2026-12-09. An empty key matches every value.
config_h1_design_reporting <-
  list(
    not_reported_rules = tibble::tribble(
      ~analysis, ~design_variant, ~human_proxy, ~not_reported_reason,
      "spatial_h1", "proxy_rank_within_unit", NA_character_,
      "not identifiable; rank collinear with the time control",
      NA_character_, "proxy_log_half_min_positive", "hyde_3_5_land_use",
      "superseded by proxy_log_hyde_fixed_floor"
    )
  )

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # Why: Fingerprint the sensitivity inputs used by the cross-run checks.
  targets::tar_target(
    name = "fingerprint_h1_proxy_inputs",
    command = compute_target_store_fingerprint(
      store = store_inputs,
      target_names = c(
        "data_h1_proxy_specifications",
        "h1_proxy_config",
        "data_h1_proxy_record_climate",
        "data_h1_proxy_slice_climate"
      ),
      runner = runner_design_sensitivity
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Fingerprint the reference outcome metrics the changes compare with.
  targets::tar_target(
    name = "fingerprint_h1_proxy_reference_outcomes",
    command = compute_target_store_fingerprint(
      store = store_reference_outcomes,
      target_names = "table_h1_proxy_outcome_metrics",
      runner = runner_reference
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Import the run specifications with their design variants.
  targets::tar_target(
    name = "data_h1_proxy_specifications",
    command = {
      fingerprint_h1_proxy_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_specifications",
        runner = runner_design_sensitivity
      )
    }
  ),
  # Why: Import the shared seed and bootstrap settings.
  targets::tar_target(
    name = "h1_proxy_config",
    command = {
      fingerprint_h1_proxy_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "h1_proxy_config",
        runner = runner_design_sensitivity
      )
    }
  ),
  # Why: Import the climate selections of the variant record histories.
  targets::tar_target(
    name = "data_h1_proxy_record_climate",
    command = {
      fingerprint_h1_proxy_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_record_climate",
        runner = runner_design_sensitivity
      )
    }
  ),
  # Why: Import the climate selections of the variant region-by-age units.
  targets::tar_target(
    name = "data_h1_proxy_slice_climate",
    command = {
      fingerprint_h1_proxy_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_slice_climate",
        runner = runner_design_sensitivity
      )
    }
  ),
  # Why: Import the reference outcome metrics (read only).
  targets::tar_target(
    name = "table_h1_proxy_reference_metrics",
    command = {
      fingerprint_h1_proxy_reference_outcomes

      load_target_store_value(
        store = store_reference_outcomes,
        target_name = "table_h1_proxy_outcome_metrics",
        runner = runner_reference
      ) |>
        dplyr::filter(
          .data[["comparison"]] == "main_proxies",
          .data[["human_proxy"]] %in%
            config_h1_design_outcomes[["main_proxies"]]
        )
    }
  ),
  # Why: List every run with its scale, variant, proxy, window, and store.
  targets::tar_target(
    name = "data_h1_proxy_runs",
    command = data_h1_proxy_specifications |>
      dplyr::mutate(
        profile_id = .data[["model_id"]],
        analysis = dplyr::if_else(
          .data[["analytical_unit"]] == "within_dataset",
          "spatial_h1",
          "temporal_h1"
        ),
        store = purrr::map_chr(
          .data[["model_id"]],
          ~ resolve_pipeline_store_path(
            data_storage_path = data_storage_path,
            store_relative_path = file.path(
              "sensitivity_analyses",
              "human_proxy_h1_design_sensitivity",
              .x
            )
          )
        )
      ) |>
      dplyr::select(
        dplyr::all_of(c(
          "profile_id", "analysis", "design_variant", "human_proxy",
          "proxy_support", "age_window", "store"
        ))
      )
  ),
  # Why: Fingerprint every run store so a refitted run invalidates the
  #   outcomes.
  targets::tar_target(
    name = "fingerprint_h1_proxy_runs",
    command = data_h1_proxy_runs |>
      dplyr::pull("store") |>
      purrr::map_chr(
        .f = ~ compute_target_store_fingerprint(
          store = .x,
          target_names = vec_run_public_targets,
          runner = runner_design_sensitivity
        )
      ) |>
      rlang::set_names(dplyr::pull(data_h1_proxy_runs, "profile_id")),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Import the public results of every run once.
  targets::tar_target(
    name = "list_h1_proxy_run_results",
    command = {
      fingerprint_h1_proxy_runs

      data_h1_proxy_runs |>
        dplyr::pull("store") |>
        purrr::map(
          .f = ~ {
            store_run <- .x

            vec_run_public_targets |>
              rlang::set_names() |>
              purrr::map(
                .f = ~ load_target_store_value(
                  store = store_run,
                  target_name = .x,
                  runner = runner_design_sensitivity
                )
              )
          }
        ) |>
        rlang::set_names(dplyr::pull(data_h1_proxy_runs, "profile_id"))
    }
  ),
  # Why: Bind one public result table across the runs of one scale.
  targets::tar_target(
    name = "list_h1_proxy_results_by_scale",
    command = c("spatial_h1", "temporal_h1") |>
      rlang::set_names() |>
      purrr::map(
        .f = ~ {
          vec_profiles <-
            data_h1_proxy_runs |>
            dplyr::filter(.data[["analysis"]] == .x) |>
            dplyr::pull("profile_id")

          vec_run_public_targets |>
            rlang::set_names() |>
            purrr::map(
              .f = ~ {
                target_name <- .x

                list_h1_proxy_run_results[vec_profiles] |>
                  purrr::map(target_name) |>
                  dplyr::bind_rows()
              }
            )
        }
      )
  ),
  # Why: Prove that every spatial H1 run used the climate block selected
  #   once for each variant record history.
  targets::tar_target(
    name = "table_h1_proxy_shared_climate_check_records",
    command = validate_shared_climate_selection_across_runs(
      data_used =
        list_h1_proxy_results_by_scale[["spatial_h1"]][[
          "table_h1_proxy_climate_used"
        ]],
      data_shared = data_h1_proxy_record_climate,
      unit_columns = c("window_id", "dataset_id")
    )
  ),
  # Why: Prove that every temporal H1 run used the climate block selected
  #   once for each variant region-by-age unit.
  targets::tar_target(
    name = "table_h1_proxy_shared_climate_check_slices",
    command = validate_shared_climate_selection_across_runs(
      data_used =
        list_h1_proxy_results_by_scale[["temporal_h1"]][[
          "table_h1_proxy_climate_used"
        ]],
      data_shared = data_h1_proxy_slice_climate,
      unit_columns = c("slice_set", "region", "age")
    )
  ),
  # Why: Group the runs compared with each other: the runs of one variant,
  #   window, and scale, plus any runs a variant takes from another.
  targets::tar_target(
    name = "data_h1_proxy_comparison_sets",
    command = dplyr::bind_rows(
      data_h1_proxy_runs,
      config_h1_design_outcomes[["borrowed_runs"]] |>
        dplyr::inner_join(
          data_h1_proxy_runs |>
            dplyr::select(-dplyr::all_of("store")),
          by = dplyr::join_by(
            source_variant == design_variant,
            human_proxy
          )
        ) |>
        dplyr::select(-dplyr::all_of("source_variant"))
    ) |>
      dplyr::semi_join(
        data_h1_proxy_runs,
        by = c("design_variant", "age_window", "analysis")
      ) |>
      dplyr::summarise(
        profiles = list(.data[["profile_id"]]),
        n_proxies = dplyr::n_distinct(.data[["human_proxy"]]),
        .by = dplyr::all_of(c("design_variant", "age_window", "analysis"))
      )
  ),
  # Why: Prove that the common-cohort runs compared with each other had
  #   identical units.
  targets::tar_target(
    name = "table_h1_proxy_common_units_check",
    command = data_h1_proxy_comparison_sets |>
      dplyr::filter(.data[["age_window"]] == "common_cohort") |>
      dplyr::mutate(
        check = purrr::map2(
          .data[["profiles"]],
          .data[["analysis"]],
          .f = ~ validate_human_proxy_common_units(
            data_run_units =
              list_h1_proxy_results_by_scale[[.y]][[
                "data_h1_proxy_run_units"
              ]] |>
                dplyr::filter(.data[["profile_id"]] %in% .x),
            unit_columns = if (
              identical(.y, "spatial_h1")
            ) {
              "dataset_id"
            } else {
              c("region", "age")
            }
          )
        )
      ) |>
      dplyr::select(-dplyr::all_of(c("age_window", "profiles", "n_proxies"))) |>
      tidyr::unnest(cols = dplyr::all_of("check"))
  ),
  # Why: Keep, per variant, window, and scale with all three main proxies,
  #   the units estimable for all three, so the proxy is the only thing
  #   that varies.
  targets::tar_target(
    name = "data_h1_proxy_comparison_units",
    command = data_h1_proxy_comparison_sets |>
      dplyr::filter(
        .data[["n_proxies"]] ==
          length(config_h1_design_outcomes[["main_proxies"]])
      ) |>
      dplyr::mutate(
        units = purrr::map2(
          .data[["profiles"]],
          .data[["analysis"]],
          .f = ~ select_shared_estimable_units(
            data_units = list_h1_proxy_results_by_scale[[.y]][[
              "data_h1_proxy_estimable_units"
            ]] |>
              dplyr::filter(.data[["profile_id"]] %in% .x),
            unit_columns = if (
              identical(.y, "spatial_h1")
            ) {
              "dataset_id"
            } else {
              c("region", "age")
            },
            required_groups = .x
          )
        ),
        n_units = purrr::map_int(.data[["units"]], nrow)
      )
  ),
  # Why: Refit the spatial H1 decision metric of each proxy on the records
  #   estimable for all three proxies of its variant and window.
  targets::tar_target(
    name = "data_h1_proxy_comparison_metrics_spatial",
    command = data_h1_proxy_comparison_units |>
      dplyr::filter(.data[["analysis"]] == "spatial_h1") |>
      dplyr::select(
        dplyr::all_of(c("design_variant", "age_window", "profiles", "units"))
      ) |>
      tidyr::unnest(cols = dplyr::all_of("profiles")) |>
      dplyr::rename(profile_id = "profiles") |>
      dplyr::mutate(
        metric = purrr::map2(
          .data[["profile_id"]],
          .data[["units"]],
          .f = ~ fit_human_proxy_spatial_decision_metric(
            data_records = list_h1_proxy_run_results[[.x]][[
              "data_h1_proxy_estimable_units"
            ]] |>
              dplyr::semi_join(.y, by = "dataset_id"),
            n_bootstrap = h1_proxy_config[["n_bootstrap"]],
            seed = h1_proxy_config[["seed"]],
            permutations = h1_proxy_config[["permutations"]],
            alpha = h1_proxy_config[["alpha"]],
            min_unique_locations = h1_proxy_config[["min_unique_locations"]],
            min_residual_df = h1_proxy_config[["min_spatial_residual_df"]],
            distance_km = h1_proxy_config[["spatial_distances_km"]]
          )
        )
      ) |>
      dplyr::select(-dplyr::all_of("units"))
  ),
  # Why: Recompute the temporal H1 decision metric of each proxy on the
  #   units estimable for all three proxies of its variant and window.
  targets::tar_target(
    name = "data_h1_proxy_comparison_metrics_temporal",
    command = data_h1_proxy_comparison_units |>
      dplyr::filter(.data[["analysis"]] == "temporal_h1") |>
      dplyr::select(
        dplyr::all_of(c("design_variant", "age_window", "profiles", "units"))
      ) |>
      tidyr::unnest(cols = dplyr::all_of("profiles")) |>
      dplyr::rename(profile_id = "profiles") |>
      dplyr::mutate(
        metric = purrr::map2(
          .data[["profile_id"]],
          .data[["units"]],
          .f = ~ summarise_human_proxy_temporal_decision_metric(
            data_composition = list_h1_proxy_run_results[[.x]][[
              "data_h1_proxy_estimable_units"
            ]] |>
              dplyr::semi_join(.y, by = c("region", "age")),
            block_length = h1_proxy_config[["temporal_block_length"]],
            n_bootstrap = h1_proxy_config[["n_bootstrap"]],
            seed = h1_proxy_config[["seed"]]
          )
        )
      ) |>
      dplyr::select(-dplyr::all_of("units"))
  ),
  # Why: Assemble every sensitivity decision metric in one long table over
  #   variant, window, and record set (shared by the three proxies, or all
  #   records of the run).
  targets::tar_target(
    name = "table_h1_proxy_sensitivity_metrics",
    command = dplyr::bind_rows(
      data_h1_proxy_comparison_metrics_spatial,
      data_h1_proxy_comparison_metrics_temporal
    ) |>
      dplyr::mutate(
        metric = purrr::map(.data[["metric"]], "metric")
      ) |>
      dplyr::select(
        dplyr::all_of(c("design_variant", "profile_id", "metric"))
      ) |>
      tidyr::unnest(cols = dplyr::all_of("metric")) |>
      dplyr::left_join(
        data_h1_proxy_runs |>
          dplyr::select(-dplyr::all_of(c("store", "design_variant"))),
        by = "profile_id"
      ) |>
      dplyr::mutate(record_set = "shared_records") |>
      dplyr::bind_rows(
        dplyr::bind_rows(
          list_h1_proxy_results_by_scale[["spatial_h1"]][[
            "table_h1_proxy_decision_metric"
          ]],
          list_h1_proxy_results_by_scale[["temporal_h1"]][[
            "table_h1_proxy_decision_metric"
          ]]
        ) |>
          dplyr::mutate(record_set = "all_records")
      ) |>
      dplyr::mutate(
        estimate = dplyr::coalesce(
          .data[["adjusted_balance"]],
          .data[["pooled_difference"]]
        ),
        n_units = dplyr::coalesce(
          .data[["n_records"]],
          .data[["n_units"]]
        ),
        n_human_greater = dplyr::coalesce(
          .data[["n_human_dominant"]],
          .data[["n_human_greater"]]
        )
      ) |>
      dplyr::select(
        dplyr::all_of(c(
          "analysis", "design_variant", "age_window", "record_set",
          "profile_id", "human_proxy", "proxy_support", "profile",
          "estimate", "lwr_95", "upr_95", "n_units", "n_human_greater",
          "mean_difference"
        ))
      ) |>
      dplyr::arrange(
        .data[["analysis"]],
        .data[["design_variant"]],
        .data[["human_proxy"]],
        .data[["age_window"]],
        .data[["record_set"]],
        .data[["profile"]]
      )
  ),
  # Why: Classify every sensitivity metric and build one outcome table per
  #   variant (decision record D5 and D6).
  targets::tar_target(
    name = "output_h1_proxy_sensitivity_outcome_table",
    command = summarise_human_proxy_outcome_table(
      data_metrics = table_h1_proxy_sensitivity_metrics,
      headline_profile = config_h1_design_outcomes[["headline_profile"]],
      row_columns = c("analysis", "design_variant", "human_proxy"),
      table_columns = c("age_window", "record_set"),
      group_columns = c("analysis", "design_variant")
    )
  ),
  # Why: Publish the outcome table: one class per variant, proxy, window,
  #   and record set.
  targets::tar_target(
    name = "table_h1_proxy_sensitivity_outcome_table",
    command = classify_human_proxy_reporting_status(
      data_rows = output_h1_proxy_sensitivity_outcome_table[["table"]],
      data_rules = config_h1_design_reporting[["not_reported_rules"]]
    )
  ),
  # Why: Pair every sensitivity metric of the new runs with the reference
  #   metric of the same scale, proxy, window, record set, and profile.
  targets::tar_target(
    name = "table_h1_proxy_sensitivity_changes_runs",
    command = table_h1_proxy_sensitivity_metrics |>
      dplyr::pull("design_variant") |>
      unique() |>
      purrr::map(
        .f = ~ summarise_human_proxy_sensitivity_changes(
          data_sensitivity = table_h1_proxy_sensitivity_metrics |>
            dplyr::filter(.data[["design_variant"]] == .x),
          data_reference = table_h1_proxy_reference_metrics |>
            dplyr::filter(.data[["gridded_support"]] == "spd_buffer"),
          key_columns = config_h1_design_outcomes[["metric_keys"]]
        ) |>
          dplyr::mutate(
            design_variant = .x,
            source = "design_sensitivity_run",
            .before = 1L
          )
      ) |>
      dplyr::bind_rows()
  ),
  # Why: Report the 50 km support of the gridded proxies from the reference
  #   outcome metrics (decision record D14 sensitivity; no refit). SPD stays
  #   at its buffer, so its rows differ only in the shared records.
  targets::tar_target(
    name = "table_h1_proxy_sensitivity_changes_support",
    command = summarise_human_proxy_sensitivity_changes(
      data_sensitivity = table_h1_proxy_reference_metrics |>
        dplyr::filter(.data[["gridded_support"]] == "radius_50km"),
      data_reference = table_h1_proxy_reference_metrics |>
        dplyr::filter(.data[["gridded_support"]] == "spd_buffer"),
      key_columns = config_h1_design_outcomes[["metric_keys"]]
    ) |>
      dplyr::mutate(
        design_variant = "radius_50km_support",
        source = "reference_single_proxy_outcomes",
        .before = 1L
      )
  ),
  # Why: Report the native-window extension (all records of each proxy's
  #   native window) against the main cell (common cohort, shared records)
  #   from the reference outcome metrics; no refit.
  targets::tar_target(
    name = "table_h1_proxy_sensitivity_changes_window",
    command = summarise_human_proxy_sensitivity_changes(
      data_sensitivity = table_h1_proxy_reference_metrics |>
        dplyr::filter(
          .data[["gridded_support"]] == "spd_buffer",
          .data[["age_window"]] == "native",
          .data[["record_set"]] == "all_records"
        ),
      data_reference = table_h1_proxy_reference_metrics |>
        dplyr::filter(
          .data[["gridded_support"]] == "spd_buffer",
          .data[["age_window"]] == "common_cohort",
          .data[["record_set"]] == "shared_records"
        ) |>
        dplyr::mutate(age_window = "native", record_set = "all_records"),
      key_columns = config_h1_design_outcomes[["metric_keys"]]
    ) |>
      dplyr::mutate(
        design_variant = "native_window_extension",
        source = "reference_single_proxy_outcomes",
        .before = 1L
      )
  ),
  # Why: Publish every paired change, for every profile and record set, with
  #   the rows that are not reported as results flagged.
  targets::tar_target(
    name = "table_h1_proxy_sensitivity_changes",
    command = classify_human_proxy_reporting_status(
      data_rows = dplyr::bind_rows(
        table_h1_proxy_sensitivity_changes_runs,
        table_h1_proxy_sensitivity_changes_support,
        table_h1_proxy_sensitivity_changes_window
      ) |>
        dplyr::arrange(
          .data[["design_variant"]],
          .data[["analysis"]],
          .data[["human_proxy"]],
          .data[["age_window"]],
          .data[["record_set"]],
          .data[["profile"]]
        ),
      data_rules = config_h1_design_reporting[["not_reported_rules"]]
    )
  ),
  # Why: Publish the acceptance table of the issue: headline profile and the
  #   two decision-record cells, one row per sensitivity, scale, proxy, and
  #   window, with the class flags of the other profiles beside it and the
  #   reporting flag of the changes table.
  targets::tar_target(
    name = "table_h1_proxy_sensitivity_acceptance",
    command = table_h1_proxy_sensitivity_changes |>
      dplyr::semi_join(
        config_h1_design_outcomes[["decision_cells"]],
        by = c("age_window", "record_set")
      ) |>
      dplyr::filter(
        .data[["profile"]] == config_h1_design_outcomes[["headline_profile"]]
      ) |>
      dplyr::left_join(
        table_h1_proxy_sensitivity_changes |>
          dplyr::filter(
            .data[["profile"]] !=
              config_h1_design_outcomes[["headline_profile"]]
          ) |>
          dplyr::select(
            dplyr::all_of(c(
              "design_variant", "analysis", "human_proxy", "age_window",
              "record_set", "profile", "class_changes"
            ))
          ) |>
          tidyr::pivot_wider(
            names_from = "profile",
            values_from = "class_changes",
            names_prefix = "class_changes_"
          ),
        by = c(
          "design_variant", "analysis", "human_proxy", "age_window",
          "record_set"
        )
      )
  ),
  # Why: Publish the shared units of every variant, window, and scale.
  targets::tar_target(
    name = "table_h1_proxy_sensitivity_units",
    command = data_h1_proxy_comparison_units |>
      dplyr::select(
        dplyr::all_of(c("design_variant", "age_window", "analysis", "units"))
      ) |>
      tidyr::unnest(cols = dplyr::all_of("units"))
  ),
  # Why: Publish the status of every unit of every run.
  targets::tar_target(
    name = "table_h1_proxy_sensitivity_status",
    command = dplyr::bind_rows(
      spatial_h1 =
        list_h1_proxy_results_by_scale[["spatial_h1"]][[
          "table_h1_proxy_status"
        ]],
      temporal_h1 =
        list_h1_proxy_results_by_scale[["temporal_h1"]][[
          "table_h1_proxy_status"
        ]],
      .id = "analysis"
    ) |>
      dplyr::count(
        .data[["analysis"]],
        .data[["profile_id"]],
        .data[["status"]],
        name = "n_units"
      )
  ),
  # Why: Export the outcome tables under stable file names.
  targets::tar_target(
    name = "files_h1_proxy_sensitivity_tables",
    command = {
      table_h1_proxy_shared_climate_check_records

      table_h1_proxy_shared_climate_check_slices

      list_tables <-
        list(
          human_proxies__design_sensitivity__metrics =
            table_h1_proxy_sensitivity_metrics,
          human_proxies__design_sensitivity__outcome_summary =
            output_h1_proxy_sensitivity_outcome_table[["summary"]],
          human_proxies__design_sensitivity__outcome_table =
            table_h1_proxy_sensitivity_outcome_table,
          human_proxies__design_sensitivity__changes =
            table_h1_proxy_sensitivity_changes,
          human_proxies__design_sensitivity__acceptance =
            table_h1_proxy_sensitivity_acceptance,
          human_proxies__design_sensitivity__comparison_units =
            table_h1_proxy_sensitivity_units,
          human_proxies__design_sensitivity__model_status =
            table_h1_proxy_sensitivity_status,
          human_proxies__design_sensitivity__common_units_check =
            table_h1_proxy_common_units_check
        )

      vec_paths <-
        file.path(path_tables, stringr::str_c(names(list_tables), ".csv")) |>
        rlang::set_names(names(list_tables))

      save_collinearity_managed_hvarpart_tables(list_tables, vec_paths)
    },
    format = "file"
  )
)
