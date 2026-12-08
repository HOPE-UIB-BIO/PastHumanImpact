#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#        Single-proxy H1 robustness: refitted variant runs
#           (neighbourhood size, reduced PAP responses,
#                 and reproduction of the main runs)
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Refits single-proxy spatial and temporal H1 runs that differ from the main
#   runs in one setting and compares their decision metrics with the main
#   runs (issue #353).
# Run with:
#   R/analyses/91_sensitivity_analyses/human_proxy_robustness/00_run.R
# Sourcing this script only declares targets; it does not execute them.
# One script serves three stores. The check (neighbourhood_size,
#   reduced_paps, or model_diagnostics) is declared per store in the
#   script_profile column of R/analyses/00_profiles/pipeline_contracts.csv
#   and selects the rows of robustness_runs.csv; calls without a registered
#   store, such as targets::tar_manifest(), see neighbourhood_size.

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

robustness_check <-
  resolve_pipeline_profile(
    data_contracts = data_pipeline_contracts,
    script = file.path(
      "R", "analyses", "91_sensitivity_analyses", "human_proxy_robustness",
      "variant_runs", "pipeline.R"
    ),
    store = targets::tar_path_store(),
    data_storage_path = data_storage_path,
    default_profile = "neighbourhood_size"
  )

path_robustness_runs <-
  here::here(
    "R", "analyses", "91_sensitivity_analyses", "human_proxy_robustness",
    "robustness_runs.csv"
  )

path_tables <-
  here::here("Outputs", "Tables", "H1", "Proxies", "Robustness")

runner_human_proxies <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R"

runner_data_preparation <-
  "R/analyses/01_data_preparation/00_run.R"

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

store_human_proxies <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "data_preparation/human_proxies"
  )

store_spd <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "data_preparation/spd"
  )

# Gridded supports added to the units; radius_50km is rebuilt only to check
#   the join against the stored 50 km columns.
vec_gridded_supports <-
  c("cell", "radius_10km", "radius_25km", "radius_50km")

vec_gridded_proxies <-
  c("kk10", "hyde_3_5_land_use")

vec_spd_radii_km <-
  c(250, 500)

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # Why: Fingerprint the shared single-proxy inputs so changes to units,
  #   climate selections, or settings invalidate the variant runs.
  targets::tar_target(
    name = "fingerprint_robustness_inputs",
    command = compute_target_store_fingerprint(
      store = store_inputs,
      target_names = c(
        "h1_proxy_config",
        "h1_proxy_response_variables",
        "data_h1_proxy_meta",
        "data_h1_proxy_windows",
        "data_h1_proxy_record_units",
        "data_h1_proxy_slice_units",
        "data_h1_proxy_record_climate",
        "data_h1_proxy_slice_climate"
      ),
      runner = runner_human_proxies
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Fingerprint the proxy layer and the SPD radius product that supply
  #   the other neighbourhood sizes.
  targets::tar_target(
    name = "fingerprint_robustness_layers",
    command = c(
      compute_target_store_fingerprint(
        store = store_human_proxies,
        target_names = "data_human_proxy_values",
        runner = runner_data_preparation
      ),
      compute_target_store_fingerprint(
        store = store_spd,
        target_names = "data_spd_by_radius",
        runner = runner_data_preparation
      )
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Fingerprint the main-run outcome metrics used as the baseline.
  targets::tar_target(
    name = "fingerprint_robustness_outcomes",
    command = compute_target_store_fingerprint(
      store = store_outcomes,
      target_names = "table_h1_proxy_outcome_metrics",
      runner = runner_human_proxies
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Track the run table that defines every variant and its baseline.
  targets::tar_target(
    name = "file_robustness_runs",
    command = path_robustness_runs,
    format = "file"
  ),
  # Why: Keep the variant runs of this store's check.
  targets::tar_target(
    name = "data_robustness_runs",
    command = readr::read_csv(file_robustness_runs, show_col_types = FALSE) |>
      dplyr::filter(.data[["check"]] == robustness_check)
  ),
  # Why: Stop early unless the store resolves to a check with runs.
  targets::tar_target(
    name = "check_robustness_runs",
    command = assertthat::assert_that(
      nrow(data_robustness_runs) > 0L,
      !anyDuplicated(data_robustness_runs[["run_id"]]),
      all(data_robustness_runs[["response_set"]] %in% c("all", "reduced")),
      msg = "The store does not resolve to a check with unique runs."
    )
  ),
  # Why: Import the shared seed, thresholds, and bootstrap settings.
  targets::tar_target(
    name = "h1_proxy_config",
    command = {
      fingerprint_robustness_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "h1_proxy_config",
        runner = runner_human_proxies
      )
    }
  ),
  # Why: Import the full PAP response set of the main runs.
  targets::tar_target(
    name = "h1_proxy_response_variables",
    command = {
      fingerprint_robustness_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "h1_proxy_response_variables",
        runner = runner_human_proxies
      )
    }
  ),
  # Why: Import record regions, climate zones, and coordinates.
  targets::tar_target(
    name = "data_h1_proxy_meta",
    command = {
      fingerprint_robustness_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_meta",
        runner = runner_human_proxies
      )
    }
  ),
  # Why: Import the common-cohort and native windows of every proxy.
  targets::tar_target(
    name = "data_h1_proxy_windows",
    command = {
      fingerprint_robustness_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_windows",
        runner = runner_human_proxies
      )
    }
  ),
  # Why: Import the record histories of every window.
  targets::tar_target(
    name = "data_h1_proxy_record_units",
    command = {
      fingerprint_robustness_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_record_units",
        runner = runner_human_proxies
      )
    }
  ),
  # Why: Import the region-by-age units of both slice sets.
  targets::tar_target(
    name = "data_h1_proxy_slice_units",
    command = {
      fingerprint_robustness_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_slice_units",
        runner = runner_human_proxies
      )
    }
  ),
  # Why: Import the climate block selected once per record and window.
  targets::tar_target(
    name = "data_h1_proxy_record_climate",
    command = {
      fingerprint_robustness_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_record_climate",
        runner = runner_human_proxies
      )
    }
  ),
  # Why: Import the climate block selected once per region-by-age unit.
  targets::tar_target(
    name = "data_h1_proxy_slice_climate",
    command = {
      fingerprint_robustness_inputs

      load_target_store_value(
        store = store_inputs,
        target_name = "data_h1_proxy_slice_climate",
        runner = runner_human_proxies
      )
    }
  ),
  # Why: Diagnose PAP collinearity within region-by-climate-zone groups on
  #   the common-cohort samples, as for the R1 reduced response set.
  targets::tar_target(
    name = "output_robustness_pap_collinearity",
    command = diagnose_pap_collinearity(
      data_source = data_h1_proxy_record_units |>
        dplyr::filter(
          stringr::str_starts(.data[["window_id"]], "common_cohort")
        ) |>
        dplyr::select(dplyr::all_of(c("dataset_id", "data_merge"))) |>
        tidyr::unnest(cols = "data_merge") |>
        dplyr::select(
          dplyr::all_of(c("dataset_id", h1_proxy_response_variables))
        ) |>
        dplyr::left_join(
          data_h1_proxy_meta |>
            dplyr::select(
              dplyr::all_of(c("dataset_id", "region", "climatezone"))
            ),
          by = dplyr::join_by("dataset_id"),
          relationship = "many-to-one"
        ),
      pap_vars = h1_proxy_response_variables,
      group_var = c("region", "climatezone"),
      preference_order = h1_proxy_response_variables,
      max_cor = h1_proxy_config[["max_cor"]],
      max_vif = h1_proxy_config[["max_vif"]],
      min_rows = 30,
      quiet = TRUE
    )
  ),
  # Why: Keep the PAPs selected in at least half of the eligible groups as
  #   the reduced response set.
  targets::tar_target(
    name = "data_robustness_reduced_responses",
    command = select_reduced_pap_predictors(
      data_collinearity = output_robustness_pap_collinearity,
      min_selected_fraction = 0.5
    )
  ),
  # Why: Import the gridded proxies at the cell, 10, 25, and 50 km supports.
  targets::tar_target(
    name = "data_robustness_gridded_values",
    command = {
      fingerprint_robustness_layers

      load_target_store_value(
        store = store_human_proxies,
        target_name = "data_human_proxy_values",
        runner = runner_data_preparation
      ) |>
        dplyr::filter(
          .data[["proxy"]] %in% vec_gridded_proxies,
          .data[["support"]] %in% vec_gridded_supports
        )
    }
  ),
  # Why: Build square-root SPD at strict 250 and 500 km radii, missing where
  #   that radius has no SPD, over the SPD native window.
  targets::tar_target(
    name = "data_robustness_spd_values",
    command = {
      fingerprint_robustness_layers

      data_spd_by_radius <-
        load_target_store_value(
          store = store_spd,
          target_name = "data_spd_by_radius",
          runner = runner_data_preparation
        )

      data_spd_window <-
        data_h1_proxy_windows |>
        dplyr::filter(.data[["human_proxy"]] == "spd")

      vec_spd_radii_km |>
        purrr::map(
          .f = ~ prepare_spd_radius_proxy_values(
            data_spd_by_radius = data_spd_by_radius,
            radius_km = .x,
            age_min = min(data_spd_window[["age_min_bp"]]),
            age_max = max(data_spd_window[["age_max_bp"]])
          )
        ) |>
        dplyr::bind_rows()
    }
  ),
  # Why: Widen the extra supports to one column per proxy and support.
  targets::tar_target(
    name = "data_robustness_proxy_columns",
    command = prepare_human_proxy_predictor_columns(
      data_proxy_values = dplyr::bind_rows(
        data_robustness_gridded_values,
        data_robustness_spd_values
      ),
      data_column_specs = dplyr::bind_rows(
        tidyr::expand_grid(
          proxy = vec_gridded_proxies,
          support = vec_gridded_supports
        ),
        tibble::tibble(
          proxy = "spd",
          support = stringr::str_c("radius_", vec_spd_radii_km, "km")
        )
      )
    ) |>
      dplyr::rename_with(
        .fn = ~ stringr::str_c("rebuilt_", .x),
        .cols = dplyr::ends_with("__radius_50km")
      ) |>
      dplyr::mutate(
        rebuilt_spd__spd_buffer = dplyr::coalesce(
          .data[["spd__radius_250km"]],
          .data[["spd__radius_500km"]]
        )
      )
  ),
  # Why: Check that the rebuilt 50 km columns and the SPD 250 km with 500 km
  #   fallback reproduce the stored columns of the record and slice units.
  targets::tar_target(
    name = "table_robustness_column_check",
    command = {
      vec_pairs <-
        c(
          kk10__radius_50km = "rebuilt_kk10__radius_50km",
          hyde_3_5_land_use__radius_50km =
            "rebuilt_hyde_3_5_land_use__radius_50km",
          spd__spd_buffer = "rebuilt_spd__spd_buffer"
        )

      dplyr::bind_rows(
        diagnose_human_proxy_unit_columns(
          data_units = data_h1_proxy_record_units,
          data_proxy_columns = data_robustness_proxy_columns,
          column_pairs = vec_pairs,
          outer_column = "dataset_id"
        ) |>
          dplyr::mutate(units = "records", .before = 1L),
        diagnose_human_proxy_unit_columns(
          data_units = data_h1_proxy_slice_units,
          data_proxy_columns = data_robustness_proxy_columns,
          column_pairs = vec_pairs,
          outer_column = "age"
        ) |>
          dplyr::mutate(units = "region_by_age", .before = 1L)
      )
    }
  ),
  # Why: Stop unless the rebuilt columns match the stored ones exactly.
  targets::tar_target(
    name = "check_robustness_column_check",
    command = assertthat::assert_that(
      all(table_robustness_column_check[["n_missing_mismatch"]] == 0L),
      all(table_robustness_column_check[["max_abs_difference"]] < 1e-10),
      all(table_robustness_column_check[["n_compared"]] > 0L),
      msg = "Rebuilt proxy columns do not reproduce the stored columns."
    )
  ),
  # Why: Add the extra supports to every record history.
  targets::tar_target(
    name = "data_robustness_record_units",
    command = {
      check_robustness_column_check

      prepare_human_proxy_unit_columns(
        data_units = data_h1_proxy_record_units,
        data_proxy_columns = data_robustness_proxy_columns |>
          dplyr::select(-dplyr::starts_with("rebuilt_")),
        outer_column = "dataset_id"
      )
    }
  ),
  # Why: Add the extra supports to every region-by-age unit.
  targets::tar_target(
    name = "data_robustness_slice_units",
    command = {
      check_robustness_column_check

      prepare_human_proxy_unit_columns(
        data_units = data_h1_proxy_slice_units,
        data_proxy_columns = data_robustness_proxy_columns |>
          dplyr::select(-dplyr::starts_with("rebuilt_")),
        outer_column = "age"
      )
    }
  ),
  # Why: Translate every variant run into its human block, window, and
  #   support with the specification builder of the main runs.
  targets::tar_target(
    name = "data_robustness_specifications",
    command = {
      check_robustness_runs

      build_human_proxy_h1_specifications(
        data_profiles = data_robustness_runs |>
          dplyr::rename(profile_id = "run_id"),
        data_windows = data_h1_proxy_windows,
        event_columns = h1_proxy_config[["event_columns"]]
      ) |>
        dplyr::left_join(
          data_robustness_runs |>
            dplyr::select(
              dplyr::all_of(c("run_id", "response_set"))
            ),
          by = dplyr::join_by("model_id" == "run_id"),
          relationship = "one-to-one"
        )
    }
  ),
  # Why: Fit every variant run with the steps of the main single-proxy runs;
  #   one branch per run keeps finished runs when a later one fails.
  targets::tar_target(
    name = "output_robustness_runs",
    command = {
      vec_responses <-
        if (
          data_robustness_specifications[["response_set"]] == "reduced"
        ) {
          data_robustness_reduced_responses
        } else {
          h1_proxy_response_variables
        }

      data_specification <-
        data_robustness_specifications |>
        dplyr::select(-dplyr::all_of("response_set"))

      if (
        data_specification[["analytical_unit"]] == "within_dataset"
      ) {
        fit_human_proxy_spatial_h1_run(
          data_record_units = data_robustness_record_units,
          data_record_climate = data_h1_proxy_record_climate,
          data_meta = data_h1_proxy_meta,
          specification = data_specification,
          response_vars = vec_responses,
          config = h1_proxy_config
        )
      } else {
        fit_human_proxy_temporal_h1_run(
          data_slice_units = data_robustness_slice_units,
          data_slice_climate = data_h1_proxy_slice_climate,
          specification = data_specification,
          response_vars = vec_responses,
          config = h1_proxy_config
        )
      }
    },
    pattern = map(data_robustness_specifications),
    iteration = "list"
  ),
  # Why: Collect the decision metric of every variant run in one row format
  #   for spatial and temporal H1.
  targets::tar_target(
    name = "table_robustness_metrics",
    command = output_robustness_runs |>
      purrr::map("metric") |>
      dplyr::bind_rows() |>
      prepare_human_proxy_metric_rows() |>
      dplyr::left_join(
        data_robustness_runs |>
          dplyr::select(
            dplyr::all_of(c(
              "run_id", "check", "response_set", "baseline_profile_id"
            ))
          ),
        by = dplyr::join_by("profile_id" == "run_id"),
        relationship = "many-to-one"
      ) |>
      dplyr::relocate(
        dplyr::all_of(c("check", "baseline_profile_id", "response_set")),
        .after = "profile_id"
      )
  ),
  # Why: Use the main-run outcome metrics on all records as the baseline of
  #   each variant.
  targets::tar_target(
    name = "data_robustness_baseline",
    command = {
      fingerprint_robustness_outcomes

      load_target_store_value(
        store = store_outcomes,
        target_name = "table_h1_proxy_outcome_metrics",
        runner = runner_human_proxies
      ) |>
        dplyr::filter(
          .data[["record_set"]] == "all_records",
          .data[["profile_id"]] %in%
            dplyr::pull(data_robustness_runs, "baseline_profile_id")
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
  # Why: Compare each variant with its main run under the decision metric.
  targets::tar_target(
    name = "table_robustness_comparison",
    command = summarise_human_proxy_robustness_comparison(
      data_metrics = table_robustness_metrics,
      data_baseline = data_robustness_baseline,
      key_columns = c("baseline_profile_id", "profile")
    )
  ),
  # Why: In the reproduction store, stop unless every rerun reproduces the
  #   decision metric of its main run.
  targets::tar_target(
    name = "check_robustness_reproduction",
    command = {
      if (
        robustness_check == "model_diagnostics"
      ) {
        table_robustness_comparison |>
          dplyr::summarise(
            max_difference = max(
              abs(.data[["estimate"]] - .data[["baseline_estimate"]]),
              abs(.data[["lwr_95"]] - .data[["baseline_lwr_95"]]),
              abs(.data[["upr_95"]] - .data[["baseline_upr_95"]])
            )
          ) |>
          dplyr::pull("max_difference") |>
          magrittr::is_less_than(1e-8) |>
          assertthat::assert_that(
            msg = "The reruns do not reproduce the main-run decision metric."
          )
      } else {
        TRUE
      }
    }
  ),
  # Why: Fingerprint the stores of the main runs whose estimable units the
  #   paired comparison reuses.
  targets::tar_target(
    name = "fingerprint_robustness_baseline_runs",
    command = data_robustness_runs |>
      dplyr::pull("baseline_profile_id") |>
      unique() |>
      purrr::map_chr(
        .f = ~ compute_target_store_fingerprint(
          store = resolve_pipeline_store_path(
            data_storage_path = data_storage_path,
            store_relative_path = file.path("analyses_h1", .x)
          ),
          target_names = "data_h1_proxy_estimable_units",
          runner = runner_human_proxies
        )
      ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Recompute the decision metric of each variant and its main run on
  #   the units estimable in both, so a changed record set does not drive
  #   the comparison (not needed for the reproduction store).
  targets::tar_target(
    name = "output_robustness_paired",
    command = {
      fingerprint_robustness_baseline_runs

      data_specification <-
        data_robustness_runs |>
        dplyr::filter(
          .data[["run_id"]] ==
            dplyr::pull(data_robustness_specifications, "model_id")
        )

      if (
        robustness_check == "model_diagnostics"
      ) {
        NULL
      } else {
        data_baseline_units <-
          load_target_store_value(
            store = resolve_pipeline_store_path(
              data_storage_path = data_storage_path,
              store_relative_path = file.path(
                "analyses_h1",
                dplyr::pull(data_specification, "baseline_profile_id")
              )
            ),
            target_name = "data_h1_proxy_estimable_units",
            runner = runner_human_proxies
          )

        compute_human_proxy_paired_metrics(
          data_variant_units = output_robustness_runs[["estimable_units"]],
          data_baseline_units = data_baseline_units,
          analysis = dplyr::if_else(
            dplyr::pull(data_specification, "analytical_unit") ==
              "within_dataset",
            "spatial_h1",
            "temporal_h1"
          ),
          config = h1_proxy_config
        ) |>
          dplyr::mutate(
            run_id = dplyr::pull(data_specification, "run_id"),
            baseline_profile_id = dplyr::pull(
              data_specification, "baseline_profile_id"
            ),
            .before = 1L
          )
      }
    },
    pattern = map(data_robustness_specifications, output_robustness_runs),
    iteration = "list"
  ),
  # Why: Collect the paired metrics in the comparison row format.
  targets::tar_target(
    name = "table_robustness_paired",
    command = {
      list_paired <-
        purrr::compact(output_robustness_paired)

      if (
        length(list_paired) == 0L
      ) {
        tibble::tibble()
      } else {
        list_paired |>
          dplyr::bind_rows() |>
          prepare_human_proxy_metric_rows()
      }
    }
  ),
  # Why: Keep the status of every record or unit of every variant run.
  targets::tar_target(
    name = "table_robustness_status",
    command = output_robustness_runs |>
      purrr::map("status") |>
      dplyr::bind_rows()
  ),
  # Why: Keep the unique and total adjusted R2 of every fitted unit.
  targets::tar_target(
    name = "table_robustness_unique_adjusted_r2",
    command = output_robustness_runs |>
      purrr::map("unique_adjusted_r2") |>
      dplyr::bind_rows()
  ),
  # Why: Keep the hierarchical contributions with each model's total
  #   adjusted R2.
  targets::tar_target(
    name = "table_robustness_components",
    command = output_robustness_runs |>
      purrr::map("components") |>
      dplyr::bind_rows()
  ),
  # Why: Keep the residual Moran's I tests of every fitted unit model.
  targets::tar_target(
    name = "table_robustness_residual_moran",
    command = output_robustness_runs |>
      purrr::map("residual_moran") |>
      dplyr::bind_rows()
  ),
  # Why: Keep the Moran's I of the record balances before and after dbMEM
  #   control of every spatial H1 run.
  targets::tar_target(
    name = "table_robustness_balance_moran",
    command = output_robustness_runs |>
      purrr::map("moran_diagnostics") |>
      dplyr::bind_rows()
  ),
  # Why: Export the run tables of this check.
  targets::tar_target(
    name = "files_robustness_tables",
    command = {
      check_robustness_reproduction

      list_tables <-
        list(
          metrics = table_robustness_metrics,
          comparison = table_robustness_comparison,
          paired = table_robustness_paired,
          column_check = table_robustness_column_check,
          reduced_responses = tibble::tibble(
            response = data_robustness_reduced_responses
          ),
          model_status = table_robustness_status,
          unique_adjusted_r2 = table_robustness_unique_adjusted_r2,
          residual_moran = table_robustness_residual_moran,
          balance_moran = table_robustness_balance_moran
        ) |>
        purrr::discard(.p = ~ nrow(.x) == 0L)

      vec_names <-
        stringr::str_c(
          "human_proxies__robustness__", robustness_check, "__",
          names(list_tables)
        )

      vec_paths <-
        file.path(
          path_tables, robustness_check, stringr::str_c(vec_names, ".csv")
        ) |>
        rlang::set_names(names(list_tables))

      save_collinearity_managed_hvarpart_tables(list_tables, vec_paths)
    },
    format = "file"
  )
)
