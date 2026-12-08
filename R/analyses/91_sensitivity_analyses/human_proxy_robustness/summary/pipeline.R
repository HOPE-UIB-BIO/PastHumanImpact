#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#        Single-proxy H1 robustness: comparison tables and
#                   model diagnostics per proxy
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Assembles one comparison table per robustness check and human proxy
#   (issue #353): share of human-dominant units, overall adjusted balance,
#   and outcome class against the main run, plus residual Moran's I and
#   adjusted R2 of the main runs.
# Run with:
#   R/analyses/91_sensitivity_analyses/human_proxy_robustness/00_run.R
# Sourcing this script only declares targets; it does not execute them.

#----------------------------------------------------------#
# 0. Configure pipeline -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

path_tables <-
  here::here("Outputs", "Tables", "H1", "Proxies", "Robustness")

runner_human_proxies <-
  "R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/00_run.R"

runner_robustness <-
  "R/analyses/91_sensitivity_analyses/human_proxy_robustness/00_run.R"

store_outcomes <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "analyses_h1/human_proxy_outcomes"
  )

vec_robustness_stores <-
  c(
    "neighbourhood_size", "reduced_paps", "model_diagnostics",
    "spatial_robustness"
  ) |>
  rlang::set_names() |>
  purrr::map_chr(
    .f = ~ resolve_pipeline_store_path(
      data_storage_path = data_storage_path,
      store_relative_path = file.path(
        "sensitivity_analyses", "human_proxy_robustness", .x
      )
    )
  )

vec_main_proxies <-
  c("spd", "kk10", "hyde_3_5_land_use")

vec_comparison_columns <-
  c(
    "check", "variant", "source", "analysis", "human_proxy", "age_window",
    "profile", "is_headline_profile", "profile_id", "baseline_profile_id",
    "estimate", "lwr_95", "upr_95", "outcome_class", "n_units",
    "n_human_greater", "share_human_greater", "baseline_estimate",
    "baseline_lwr_95", "baseline_upr_95", "baseline_outcome_class",
    "baseline_n_units", "baseline_share_human_greater", "class_changed"
  )

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # Why: Fingerprint the main-run outcome metrics.
  targets::tar_target(
    name = "fingerprint_robustness_summary_outcomes",
    command = compute_target_store_fingerprint(
      store = store_outcomes,
      target_names = "table_h1_proxy_outcome_metrics",
      runner = runner_human_proxies
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Fingerprint the variant-run stores of every check.
  targets::tar_target(
    name = "fingerprint_robustness_summary_variants",
    command = vec_robustness_stores[
      c("neighbourhood_size", "reduced_paps", "model_diagnostics")
    ] |>
      purrr::map_chr(
        .f = ~ compute_target_store_fingerprint(
          store = .x,
          target_names = c(
            "table_robustness_comparison",
            "table_robustness_paired",
            "table_robustness_unique_adjusted_r2",
            "table_robustness_residual_moran",
            "table_robustness_balance_moran"
          ),
          runner = runner_robustness
        )
      ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Fingerprint the thinning and leave-one-out store.
  targets::tar_target(
    name = "fingerprint_robustness_summary_spatial",
    command = compute_target_store_fingerprint(
      store = vec_robustness_stores[["spatial_robustness"]],
      target_names = c(
        "table_spatial_robustness_thinning",
        "table_spatial_robustness_leave_out_spatial",
        "table_spatial_robustness_leave_out_temporal",
        "table_spatial_robustness_leave_out_reselected"
      ),
      runner = runner_robustness
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Import the main-run outcome metrics on all records.
  targets::tar_target(
    name = "data_robustness_summary_outcomes",
    command = {
      fingerprint_robustness_summary_outcomes

      load_target_store_value(
        store = store_outcomes,
        target_name = "table_h1_proxy_outcome_metrics",
        runner = runner_human_proxies
      ) |>
        dplyr::filter(
          .data[["record_set"]] == "all_records",
          .data[["human_proxy"]] %in% vec_main_proxies
        ) |>
        dplyr::mutate(
          share_human_greater = .data[["n_human_greater"]] /
            .data[["n_units"]],
          outcome_class = classify_human_climate_outcome(
            lwr = .data[["lwr_95"]],
            upr = .data[["upr_95"]]
          )
        ) |>
        dplyr::select(-dplyr::any_of("mean_difference")) |>
        dplyr::distinct(
          dplyr::across(dplyr::all_of(c("profile_id", "profile"))),
          .keep_all = TRUE
        )
    }
  ),
  # Why: Import the variant comparisons of the refitted checks.
  targets::tar_target(
    name = "data_robustness_summary_variants",
    command = {
      fingerprint_robustness_summary_variants

      c("neighbourhood_size", "reduced_paps") |>
        purrr::map(
          .f = ~ load_target_store_value(
            store = vec_robustness_stores[[.x]],
            target_name = "table_robustness_comparison",
            runner = runner_robustness
          )
        ) |>
        dplyr::bind_rows() |>
        dplyr::mutate(
          variant = dplyr::if_else(
            .data[["check"]] == "reduced_paps",
            "reduced_pap_responses",
            .data[["proxy_support"]]
          ),
          source = "refitted"
        )
    }
  ),
  # Why: Add the 50 km gridded runs, already fitted as main-run profiles,
  #   to the neighbourhood-size comparison against the SPD-buffer runs.
  targets::tar_target(
    name = "data_robustness_summary_existing_50km",
    command = summarise_human_proxy_robustness_comparison(
      data_metrics = data_robustness_summary_outcomes |>
        dplyr::filter(.data[["proxy_support"]] == "radius_50km") |>
        dplyr::mutate(
          check = "neighbourhood_size",
          variant = "radius_50km",
          source = "reused_human_proxy_h1",
          baseline_profile_id = stringr::str_replace(
            .data[["profile_id"]], "radius_50km", "spd_buffer"
          )
        ),
      data_baseline = data_robustness_summary_outcomes |>
        dplyr::filter(.data[["proxy_support"]] == "spd_buffer") |>
        dplyr::rename(baseline_profile_id = "profile_id"),
      key_columns = c("baseline_profile_id", "profile")
    )
  ),
  # Why: Compare the signed and exclude-negative profiles with the headline
  #   zero-truncated profile of each main run (main-run outputs reused).
  targets::tar_target(
    name = "data_robustness_summary_profiles",
    command = {
      data_main <-
        data_robustness_summary_outcomes |>
        dplyr::filter(.data[["proxy_support"]] == "spd_buffer")

      data_main |>
        dplyr::filter(.data[["profile"]] != "zero_truncated") |>
        dplyr::left_join(
          data_main |>
            dplyr::filter(.data[["profile"]] == "zero_truncated") |>
            dplyr::select(
              dplyr::all_of(c(
                "profile_id", "estimate", "lwr_95", "upr_95",
                "outcome_class", "n_units", "share_human_greater"
              ))
            ) |>
            dplyr::rename_with(
              .fn = ~ stringr::str_c("baseline_", .x),
              .cols = -dplyr::all_of("profile_id")
            ),
          by = dplyr::join_by("profile_id"),
          relationship = "many-to-one"
        ) |>
        dplyr::mutate(
          check = "response_profile",
          variant = .data[["profile"]],
          source = "reused_human_proxy_h1",
          baseline_profile_id = .data[["profile_id"]],
          is_headline_profile = FALSE,
          class_changed =
            .data[["outcome_class"]] != .data[["baseline_outcome_class"]]
        )
    }
  ),
  # Why: Import the thinning and leave-one-out comparisons.
  targets::tar_target(
    name = "data_robustness_summary_spatial",
    command = {
      fingerprint_robustness_summary_spatial

      # Spatial H1 leave-one-out with the dbMEM selection held fixed is kept
      #   as a secondary check; the reselected version is the main one.
      list_tables <-
        c(
          thinning = "table_spatial_robustness_thinning",
          fixed_dbmem = "table_spatial_robustness_leave_out_spatial",
          temporal = "table_spatial_robustness_leave_out_temporal",
          reselected = "table_spatial_robustness_leave_out_reselected"
        ) |>
        purrr::map(
          .f = ~ load_target_store_value(
            store = vec_robustness_stores[["spatial_robustness"]],
            target_name = .x,
            runner = runner_robustness
          )
        )

      list_tables[["fixed_dbmem"]] <-
        list_tables[["fixed_dbmem"]] |>
        dplyr::mutate(
          check = stringr::str_c(.data[["check"]], "_fixed_dbmem")
        )

      dplyr::bind_rows(list_tables) |>
        dplyr::mutate(
          variant = dplyr::if_else(
            .data[["check"]] == "thinning",
            stringr::str_c(.data[["distance_km"]], "km"),
            .data[["omitted_group"]]
          ),
          source = "re_estimated_without_refit",
          profile_id = .data[["baseline_profile_id"]]
        )
    }
  ),
  # Why: Attach the identifiers of each main run to every comparison row.
  targets::tar_target(
    name = "data_robustness_summary_runs",
    command = data_robustness_summary_outcomes |>
      dplyr::distinct(
        dplyr::across(dplyr::all_of(c(
          "profile_id", "analysis", "human_proxy", "age_window"
        )))
      ) |>
      dplyr::rename(baseline_profile_id = "profile_id")
  ),
  # Why: Assemble one comparison table across checks, filterable by check
  #   and proxy, with the outcome class change under the decision metric.
  targets::tar_target(
    name = "table_robustness_summary",
    command = dplyr::bind_rows(
      data_robustness_summary_variants,
      data_robustness_summary_existing_50km,
      data_robustness_summary_spatial,
      data_robustness_summary_profiles
    ) |>
      dplyr::select(
        -dplyr::any_of(c("analysis", "human_proxy", "age_window"))
      ) |>
      dplyr::left_join(
        data_robustness_summary_runs,
        by = dplyr::join_by("baseline_profile_id"),
        relationship = "many-to-one"
      ) |>
      dplyr::select(dplyr::all_of(vec_comparison_columns)) |>
      dplyr::arrange(
        .data[["check"]], .data[["human_proxy"]], .data[["analysis"]],
        .data[["age_window"]], .data[["variant"]], .data[["profile"]]
      )
  ),
  # Why: Count, per check and proxy, the comparisons whose outcome class
  #   differs from the main run.
  targets::tar_target(
    name = "table_robustness_summary_class_changes",
    command = table_robustness_summary |>
      dplyr::summarise(
        n_comparisons = dplyr::n(),
        n_class_changed = sum(.data[["class_changed"]], na.rm = TRUE),
        n_headline_class_changed = sum(
          .data[["class_changed"]] & .data[["is_headline_profile"]],
          na.rm = TRUE
        ),
        .by = dplyr::all_of(c("check", "human_proxy", "analysis"))
      )
  ),
  # Why: Pair the Moran's I of the record balances before and after dbMEM
  #   control in the reproduced main spatial H1 runs.
  targets::tar_target(
    name = "table_robustness_summary_balance_moran",
    command = {
      fingerprint_robustness_summary_variants

      load_target_store_value(
        store = vec_robustness_stores[["model_diagnostics"]],
        target_name = "table_robustness_balance_moran",
        runner = runner_robustness
      ) |>
        summarise_spatial_balance_moran()
    }
  ),
  # Why: Summarise the residual Moran's I tests of the unit models of the
  #   reproduced main runs (temporal within records, spatial within
  #   region-by-age units).
  targets::tar_target(
    name = "table_robustness_summary_residual_moran",
    command = {
      fingerprint_robustness_summary_variants

      data_moran <-
        load_target_store_value(
          store = vec_robustness_stores[["model_diagnostics"]],
          target_name = "table_robustness_residual_moran",
          runner = runner_robustness
        )

      summarise_residual_moran_tests(
        data_moran = data_moran,
        group_vars = intersect(
          c("profile_id", "stage", "distance_km", "distance_years"),
          names(data_moran)
        )
      )
    }
  ),
  # Why: Summarise the unique and total adjusted R2 of the unit models of
  #   the reproduced main runs per proxy and fraction.
  targets::tar_target(
    name = "table_robustness_summary_adjusted_r2",
    command = {
      fingerprint_robustness_summary_variants

      load_target_store_value(
        store = vec_robustness_stores[["model_diagnostics"]],
        target_name = "table_robustness_unique_adjusted_r2",
        runner = runner_robustness
      ) |>
        summarise_hvarpart_adjr2_distribution(
          group_vars = c("profile_id", "fraction")
        )
    }
  ),
  # Why: Export the combined tables and one comparison table per check and
  #   proxy.
  targets::tar_target(
    name = "files_robustness_summary_tables",
    command = {
      list_per_check <-
        table_robustness_summary |>
        dplyr::group_by(
          dplyr::across(dplyr::all_of(c("check", "human_proxy")))
        ) |>
        dplyr::group_split()

      names(list_per_check) <-
        list_per_check |>
        purrr::map_chr(
          .f = ~ stringr::str_c(
            "by_check__", unique(.x[["check"]]), "__",
            unique(.x[["human_proxy"]])
          )
        )

      list_tables <-
        c(
          list(
            comparison = table_robustness_summary,
            class_changes = table_robustness_summary_class_changes,
            balance_moran = table_robustness_summary_balance_moran,
            residual_moran = table_robustness_summary_residual_moran,
            adjusted_r2 = table_robustness_summary_adjusted_r2
          ),
          list_per_check
        )

      vec_paths <-
        file.path(
          path_tables,
          stringr::str_c(
            "human_proxies__robustness__", names(list_tables), ".csv"
          )
        ) |>
        rlang::set_names(names(list_tables))

      save_collinearity_managed_hvarpart_tables(list_tables, vec_paths)
    },
    format = "file"
  )
)
