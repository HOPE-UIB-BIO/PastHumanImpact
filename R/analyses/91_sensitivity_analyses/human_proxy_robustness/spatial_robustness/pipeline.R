#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#        Single-proxy H1 robustness: spatial thinning and
#            leave-one-region- or climate-zone-out
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Re-estimates the decision metric of the main single-proxy runs (square-
#   root SPD, KK10, and HYDE 3.5 land use at the SPD buffer) on spatially
#   thinned record sets and after omitting one continental region or one
#   climate zone (issue #353). Record and unit models are not refitted.
# Run with:
#   R/analyses/91_sensitivity_analyses/human_proxy_robustness/00_run.R
# Sourcing this script only declares targets; it does not execute them.

#----------------------------------------------------------#
# 0. Configure pipeline -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

path_tables <-
  here::here(
    "Outputs", "Tables", "H1", "Proxies", "Robustness", "spatial_robustness"
  )

runner_human_proxies <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R"

store_inputs <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_inputs"
  )

store_outcomes <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_outcomes"
  )

vec_main_proxies <-
  c("spd", "kk10", "hyde_3_5_land_use")

# Thinning distances and repetitions follow the R1 spatial robustness check.
vec_thinning_distances_km <-
  c(250, 500)

n_thinning_repetitions <-
  100L

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # Why: Fingerprint the shared settings and run specifications.
  targets::tar_target(
    name = "fingerprint_spatial_robustness_inputs",
    command = compute_target_store_fingerprint(
      store = store_inputs,
      target_names = c("h1_proxy_config", "data_h1_proxy_specifications"),
      runner = runner_human_proxies
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Fingerprint the main-run outcome metrics used as the baseline.
  targets::tar_target(
    name = "fingerprint_spatial_robustness_outcomes",
    command = compute_target_store_fingerprint(
      store = store_outcomes,
      target_names = "table_h1_proxy_outcome_metrics",
      runner = runner_human_proxies
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Import the shared seed, thresholds, and bootstrap settings.
  targets::tar_target(
    name = "h1_proxy_config",
    command = {
      fingerprint_spatial_robustness_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "h1_proxy_config",
        runner = runner_human_proxies
      )
    }
  ),
  # Why: List the main runs of the three main proxies at the SPD buffer.
  targets::tar_target(
    name = "data_spatial_robustness_runs",
    command = {
      fingerprint_spatial_robustness_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_specifications",
        runner = runner_human_proxies
      ) |>
        dplyr::filter(
          .data[["human_proxy"]] %in% vec_main_proxies,
          .data[["proxy_support"]] == "spd_buffer"
        ) |>
        dplyr::select(
          dplyr::all_of(c(
            "model_id", "analytical_unit", "human_proxy", "proxy_support",
            "age_window"
          ))
        ) |>
        dplyr::rename(baseline_profile_id = "model_id")
    }
  ),
  # Why: Fingerprint the stores of the main runs whose estimable units and
  #   decision metrics are reused.
  targets::tar_target(
    name = "fingerprint_spatial_robustness_baseline_runs",
    command = data_spatial_robustness_runs |>
      dplyr::pull("baseline_profile_id") |>
      purrr::map_chr(
        .f = ~ compute_target_store_fingerprint(
          store = resolve_pipeline_store_path(
            data_storage_path = data_storage_path,
            store_relative_path = file.path("analyses_h1", .x)
          ),
          target_names = c(
            "data_h1_proxy_estimable_units",
            "table_h1_proxy_decision_metric"
          ),
          runner = runner_human_proxies
        )
      ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Branch over the within-dataset (spatial H1) main runs.
  targets::tar_target(
    name = "data_spatial_robustness_spatial_runs",
    command = data_spatial_robustness_runs |>
      dplyr::filter(.data[["analytical_unit"]] == "within_dataset")
  ),
  # Why: Branch over the time-slice (temporal H1) main runs.
  targets::tar_target(
    name = "data_spatial_robustness_temporal_runs",
    command = data_spatial_robustness_runs |>
      dplyr::filter(.data[["analytical_unit"]] == "time_slice")
  ),
  # Why: Thin the estimable records of each spatial H1 run within region by
  #   climate-zone strata (100 repetitions at 250 and 500 km), list the
  #   leave-one-out subsets, and re-estimate the decision metric on each
  #   subset with the dbMEMs selected on all records.
  targets::tar_target(
    name = "output_spatial_robustness_spatial",
    command = {
      fingerprint_spatial_robustness_baseline_runs

      value_profile_id <-
        dplyr::pull(data_spatial_robustness_spatial_runs, "baseline_profile_id")

      store_run <-
        resolve_pipeline_store_path(
          data_storage_path = data_storage_path,
          store_relative_path = file.path("analyses_h1", value_profile_id)
        )

      data_records <-
        load_target_store_value(
          store = store_run,
          target_name = "data_h1_proxy_estimable_units",
          runner = runner_human_proxies
        )

      data_thinning <-
        select_spatial_thinning(
          data_source = data_records,
          strata = c("region", "climatezone"),
          distance_km = vec_thinning_distances_km,
          repetitions = n_thinning_repetitions,
          id_col = "model_id",
          seed = h1_proxy_config[["seed"]]
        )

      data_subsets <-
        build_spatial_robustness_subsets(
          data_records = data_records,
          data_thinning = data_thinning
        )

      res_thinning <-
        compute_human_proxy_spatial_subset_metrics(
          data_records = data_records,
          data_subsets = data_subsets |>
            dplyr::filter(.data[["check"]] == "thinning"),
          n_bootstrap = 0L,
          seed = h1_proxy_config[["seed"]],
          permutations = h1_proxy_config[["permutations"]],
          alpha = h1_proxy_config[["alpha"]],
          min_unique_locations = h1_proxy_config[["min_unique_locations"]],
          min_residual_df = h1_proxy_config[["min_spatial_residual_df"]],
          distance_km = h1_proxy_config[["spatial_distances_km"]]
        )

      res_leave_out <-
        compute_human_proxy_spatial_subset_metrics(
          data_records = data_records,
          data_subsets = data_subsets |>
            dplyr::filter(.data[["check"]] != "thinning"),
          n_bootstrap = h1_proxy_config[["n_bootstrap"]],
          seed = h1_proxy_config[["seed"]],
          permutations = h1_proxy_config[["permutations"]],
          alpha = h1_proxy_config[["alpha"]],
          min_unique_locations = h1_proxy_config[["min_unique_locations"]],
          min_residual_df = h1_proxy_config[["min_spatial_residual_df"]],
          distance_km = h1_proxy_config[["spatial_distances_km"]]
        )

      data_subset_info <-
        data_subsets |>
        dplyr::summarise(
          n_subset_records = dplyr::n(),
          .by = dplyr::all_of(c(
            "subset_id", "check", "distance_km", "repetition",
            "omitted_group"
          ))
        )

      list(
        baseline_profile_id = value_profile_id,
        decision_metric = load_target_store_value(
          store = store_run,
          target_name = "table_h1_proxy_decision_metric",
          runner = runner_human_proxies
        ),
        thinning = res_thinning[["metric"]] |>
          dplyr::left_join(
            data_subset_info,
            by = dplyr::join_by("subset_id"),
            relationship = "many-to-one"
          ),
        leave_out = res_leave_out[["metric"]] |>
          dplyr::left_join(
            data_subset_info,
            by = dplyr::join_by("subset_id"),
            relationship = "many-to-one"
          ),
        full_estimates = res_thinning[["full_estimates"]]
      )
    },
    pattern = map(data_spatial_robustness_spatial_runs),
    iteration = "list"
  ),
  # Why: Re-estimate the temporal decision metric of each temporal H1 run
  #   after omitting the units of one continental region at a time.
  targets::tar_target(
    name = "output_spatial_robustness_temporal",
    command = {
      fingerprint_spatial_robustness_baseline_runs

      value_profile_id <-
        dplyr::pull(
          data_spatial_robustness_temporal_runs, "baseline_profile_id"
        )

      load_target_store_value(
        store = resolve_pipeline_store_path(
          data_storage_path = data_storage_path,
          store_relative_path = file.path("analyses_h1", value_profile_id)
        ),
        target_name = "data_h1_proxy_estimable_units",
        runner = runner_human_proxies
      ) |>
        summarise_human_proxy_temporal_leave_region_out(
          block_length = h1_proxy_config[["temporal_block_length"]],
          n_bootstrap = h1_proxy_config[["n_bootstrap"]],
          seed = h1_proxy_config[["seed"]]
        ) |>
        dplyr::mutate(
          baseline_profile_id = value_profile_id,
          check = "leave_region_out",
          .before = 1L
        )
    },
    pattern = map(data_spatial_robustness_temporal_runs),
    iteration = "list"
  ),
  # Why: Re-estimate the full decision metric, including a new dbMEM
  #   selection, after omitting each region or climate zone, because a dbMEM
  #   selection held fixed from all records can be ill-conditioned once a
  #   whole spatial cluster is removed.
  targets::tar_target(
    name = "output_spatial_robustness_leave_out_reselected",
    command = {
      fingerprint_spatial_robustness_baseline_runs

      value_profile_id <-
        dplyr::pull(data_spatial_robustness_spatial_runs, "baseline_profile_id")

      data_records <-
        load_target_store_value(
          store = resolve_pipeline_store_path(
            data_storage_path = data_storage_path,
            store_relative_path = file.path("analyses_h1", value_profile_id)
          ),
          target_name = "data_h1_proxy_estimable_units",
          runner = runner_human_proxies
        )

      data_subsets <-
        build_spatial_robustness_subsets(
          data_records = data_records,
          data_thinning = tibble::tibble(
            model_id = character(),
            distance_km = numeric(),
            repetition = integer()
          )
        ) |>
        dplyr::filter(.data[["check"]] != "all_records")

      data_subsets |>
        dplyr::distinct(
          dplyr::across(dplyr::all_of(c(
            "subset_id", "check", "omitted_group"
          )))
        ) |>
        purrr::pmap(
          .f = ~ {
            value_subset <- ..1

            value_check <- ..2

            value_group <- ..3

            vec_kept <-
              data_subsets |>
              dplyr::filter(.data[["subset_id"]] == value_subset) |>
              dplyr::pull("model_id")

            fit_human_proxy_spatial_decision_metric(
              data_records = data_records |>
                dplyr::filter(.data[["model_id"]] %in% vec_kept),
              n_bootstrap = h1_proxy_config[["n_bootstrap"]],
              seed = h1_proxy_config[["seed"]],
              permutations = h1_proxy_config[["permutations"]],
              alpha = h1_proxy_config[["alpha"]],
              min_unique_locations = h1_proxy_config[["min_unique_locations"]],
              min_residual_df = h1_proxy_config[["min_spatial_residual_df"]],
              distance_km = h1_proxy_config[["spatial_distances_km"]]
            )[["metric"]] |>
              dplyr::mutate(
                subset_id = value_subset,
                check = value_check,
                omitted_group = value_group,
                n_subset_records = length(vec_kept),
                .before = 1L
              )
          }
        ) |>
        dplyr::bind_rows() |>
        dplyr::mutate(baseline_profile_id = value_profile_id, .before = 1L)
    },
    pattern = map(data_spatial_robustness_spatial_runs),
    iteration = "list"
  ),
  # Why: Compare each leave-one-out estimate with a new dbMEM selection with
  #   its main run.
  targets::tar_target(
    name = "table_spatial_robustness_leave_out_reselected",
    command = output_spatial_robustness_leave_out_reselected |>
      dplyr::bind_rows() |>
      prepare_human_proxy_metric_rows() |>
      summarise_human_proxy_robustness_comparison(
        data_baseline = data_spatial_robustness_baseline,
        key_columns = c("baseline_profile_id", "profile")
      )
  ),
  # Why: Check that the all-records subset reproduces each run's decision
  #   metric, so the subset estimates share the main-run design.
  targets::tar_target(
    name = "table_spatial_robustness_reproduction",
    command = output_spatial_robustness_spatial |>
      purrr::map(
        .f = ~ .x[["leave_out"]] |>
          dplyr::filter(.data[["check"]] == "all_records") |>
          dplyr::select(
            dplyr::all_of(c(
              "profile", "adjusted_balance", "lwr_95", "upr_95"
            ))
          ) |>
          dplyr::inner_join(
            .x[["decision_metric"]] |>
              dplyr::select(
                dplyr::all_of(c(
                  "profile", "adjusted_balance", "lwr_95", "upr_95"
                ))
              ),
            by = dplyr::join_by("profile"),
            suffix = c("", "_main"),
            relationship = "one-to-one"
          ) |>
          dplyr::mutate(
            baseline_profile_id = .x[["baseline_profile_id"]],
            difference_estimate = abs(
              .data[["adjusted_balance"]] - .data[["adjusted_balance_main"]]
            ),
            difference_interval = pmax(
              abs(.data[["lwr_95"]] - .data[["lwr_95_main"]]),
              abs(.data[["upr_95"]] - .data[["upr_95_main"]])
            ),
            .before = 1L
          )
      ) |>
      dplyr::bind_rows()
  ),
  # Why: Stop unless every run and profile is reproduced on all records.
  targets::tar_target(
    name = "check_spatial_robustness_reproduction",
    command = assertthat::assert_that(
      nrow(table_spatial_robustness_reproduction) ==
        3L * nrow(data_spatial_robustness_spatial_runs),
      all(table_spatial_robustness_reproduction[["difference_estimate"]] <
        1e-8),
      msg = "The all-records subset does not reproduce the decision metric."
    )
  ),
  # Why: Use the main-run outcome metrics on all records as the baseline.
  targets::tar_target(
    name = "data_spatial_robustness_baseline",
    command = {
      fingerprint_spatial_robustness_outcomes

      load_target_store_value(
        store = store_outcomes,
        target_name = "table_h1_proxy_outcome_metrics",
        runner = runner_human_proxies
      ) |>
        dplyr::filter(
          .data[["record_set"]] == "all_records",
          .data[["profile_id"]] %in%
            dplyr::pull(data_spatial_robustness_runs, "baseline_profile_id")
        ) |>
        dplyr::mutate(
          share_human_greater = .data[["n_human_greater"]] /
            .data[["n_units"]],
          outcome_class = classify_human_climate_outcome(
            lwr = .data[["lwr_95"]],
            upr = .data[["upr_95"]]
          )
        ) |>
        dplyr::select(
          dplyr::all_of(c(
            "profile_id", "profile", "estimate", "lwr_95", "upr_95",
            "outcome_class", "n_units", "share_human_greater"
          ))
        ) |>
        dplyr::distinct() |>
        dplyr::rename(baseline_profile_id = "profile_id")
    }
  ),
  # Why: Summarise thinning per run, distance, and profile: median balance,
  #   2.5-97.5% range across repetitions, and share with the full-data sign.
  targets::tar_target(
    name = "table_spatial_robustness_thinning",
    command = {
      check_spatial_robustness_reproduction

      output_spatial_robustness_spatial |>
        purrr::map(
          .f = ~ summarise_spatial_thinning_metrics(
            data_subset_metrics = .x[["thinning"]],
            data_full_estimates = .x[["full_estimates"]]
          ) |>
            dplyr::mutate(
              baseline_profile_id = .x[["baseline_profile_id"]],
              check = "thinning",
              .before = 1L
            )
        ) |>
        dplyr::bind_rows() |>
        prepare_human_proxy_metric_rows() |>
        summarise_human_proxy_robustness_comparison(
          data_baseline = data_spatial_robustness_baseline,
          key_columns = c("baseline_profile_id", "profile")
        )
    }
  ),
  # Why: Compare each leave-one-region-out and leave-one-climate-zone-out
  #   spatial H1 estimate with its main run.
  targets::tar_target(
    name = "table_spatial_robustness_leave_out_spatial",
    command = {
      check_spatial_robustness_reproduction

      output_spatial_robustness_spatial |>
        purrr::map(
          .f = ~ .x[["leave_out"]] |>
            dplyr::filter(.data[["check"]] != "all_records") |>
            dplyr::mutate(
              baseline_profile_id = .x[["baseline_profile_id"]],
              .before = 1L
            )
        ) |>
        dplyr::bind_rows() |>
        prepare_human_proxy_metric_rows() |>
        summarise_human_proxy_robustness_comparison(
          data_baseline = data_spatial_robustness_baseline,
          key_columns = c("baseline_profile_id", "profile")
        )
    }
  ),
  # Why: Compare each leave-one-region-out temporal H1 estimate with its
  #   main run.
  targets::tar_target(
    name = "table_spatial_robustness_leave_out_temporal",
    command = output_spatial_robustness_temporal |>
      dplyr::bind_rows() |>
      prepare_human_proxy_metric_rows() |>
      summarise_human_proxy_robustness_comparison(
        data_baseline = data_spatial_robustness_baseline,
        key_columns = c("baseline_profile_id", "profile")
      )
  ),
  # Why: Keep every thinning repetition for distribution plots and checks.
  targets::tar_target(
    name = "table_spatial_robustness_thinning_repetitions",
    command = output_spatial_robustness_spatial |>
      purrr::map(
        .f = ~ .x[["thinning"]] |>
          dplyr::mutate(
            baseline_profile_id = .x[["baseline_profile_id"]],
            .before = 1L
          )
      ) |>
      dplyr::bind_rows()
  ),
  # Why: Export the spatial robustness tables.
  targets::tar_target(
    name = "files_spatial_robustness_tables",
    command = {
      list_tables <-
        list(
          thinning = table_spatial_robustness_thinning,
          thinning_repetitions = table_spatial_robustness_thinning_repetitions,
          leave_out_spatial = table_spatial_robustness_leave_out_spatial,
          leave_out_temporal = table_spatial_robustness_leave_out_temporal,
          leave_out_spatial_reselected =
            table_spatial_robustness_leave_out_reselected,
          reproduction = table_spatial_robustness_reproduction
        )

      vec_paths <-
        file.path(
          path_tables,
          stringr::str_c(
            "human_proxies__robustness__spatial_robustness__",
            names(list_tables), ".csv"
          )
        ) |>
        rlang::set_names(names(list_tables))

      save_collinearity_managed_hvarpart_tables(list_tables, vec_paths)
    },
    format = "file"
  )
)
