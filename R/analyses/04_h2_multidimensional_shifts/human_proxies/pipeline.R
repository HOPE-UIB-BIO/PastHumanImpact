#----------------------------------------------------------#
#
#
#                     GlobalHumanImpact
#
#        H2 multidimensional shifts once per human proxy
#
#
#                   O. Mottl, V.A. Felde
#                         2026
#
#----------------------------------------------------------#
# Defines the single-proxy H2 target graph: one HVarPart run per H2 profile
#   (square-root SPD, KK10, and HYDE 3.5 land use at the SPD buffer, each in
#   the common-cohort and the native window), the decision metric on the
#   groups estimable for every proxy, the same metric without groups that use
#   an accepted failing predictor model, and the outcome table.
# Run with:
#   R/analyses/04_h2_multidimensional_shifts/human_proxies/00_run.R
# Sourcing this script only declares targets; it does not execute them.

#----------------------------------------------------------#
# 0. Configure pipeline -----
#----------------------------------------------------------#

library(here)

source(here::here("R/00_Config_file.R"))

store_paps <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "data_preparation/paps"
  )

runner_data_preparation <-
  "R/analyses/01_data_preparation/00_run.R"

store_temporal_inputs <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "temporal_models/inputs"
  )

store_temporal_evaluation <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "temporal_models/evaluation"
  )

store_temporal_exports <-
  resolve_pipeline_store_path(
    data_storage_path = data_storage_path,
    store_relative_path = "temporal_models/exports"
  )

runner_temporal <-
  "R/analyses/03_temporal_models/00_run.R"

path_profiles <-
  here::here("R", "analyses", "00_profiles", "analysis_profiles.csv")

path_tables <-
  here::here("Outputs", "Tables", "H2", "Proxies")

path_fit_diagnostics <-
  here::here(
    "Outputs", "Tables", "Diagnostics", "Temporal_models",
    "human_proxy_predictors__fit_diagnostics.csv"
  )

config_h2_proxies <-
  list(
    configuration_reference = "human_proxy_h2",
    climate_candidates = c(
      "temp_annual", "temp_cold", "prec_summer", "prec_win"
    ),
    max_cor = 0.8,
    max_vif = 5,
    main_window = c(2000, 8000),
    response_window = c(500, 8500),
    proxy_predictors = c(
      spd = "sqrt_spd",
      kk10 = "kk10",
      hyde_3_5_land_use = "hyde_3_5_land_use"
    ),
    support = "spd_buffer",
    n_bootstrap = 1999L,
    seed = as.integer(set_seed),
    headline_profile = "zero_truncated",
    m2_tolerance = 1e-8
  )

# Profiles are read when the graph is declared, so each H2 profile gets its
#   own run and fit targets; the registry file is also tracked below.
data_h2_profiles_declared <-
  load_analysis_profiles(path_profiles) |>
  dplyr::filter(
    .data[["configuration_reference"]] ==
      config_h2_proxies[["configuration_reference"]],
    .data[["enabled"]]
  ) |>
  dplyr::mutate(
    run_suffix = stringr::str_c(
      .data[["human_proxy"]], "_", .data[["age_window"]]
    ),
    name_run = stringr::str_c("data_h2_proxy_run_", .data[["run_suffix"]]),
    name_fit = stringr::str_c("output_hvar_h2_", .data[["run_suffix"]]),
    name_m2 = dplyr::if_else(
      .data[["age_window"]] == "native",
      "data_m2_native",
      "data_m2_filtered"
    )
  )

# Per-profile run and fit targets, spliced into the target list below.

list_profile_targets <-
  purrr::pmap(
    .l = data_h2_profiles_declared |>
      dplyr::select(
        dplyr::all_of(c(
          "profile_id", "human_proxy", "name_run", "name_fit", "name_m2"
        ))
      ),
    .f = function(profile_id, human_proxy, name_run, name_fit, name_m2) {
      list(
        # Why: Attach one human predictor to the shared climate block of the
        #   profile's window and flag the estimable groups.
        targets::tar_target_raw(
          name = name_run,
          command = rlang::expr(
            prepare_h2_human_proxy_run(
              data_predictors = data_h2_proxy_predictions,
              data_m2 = !!rlang::sym(name_m2),
              data_window = dplyr::filter(
                data_h2_proxy_windows,
                .data[["profile_id"]] == !!profile_id
              ),
              data_units = data_h2_climate_units,
              data_climate = data_h2_climate_selection,
              data_variation = data_h2_proxy_variation
            )
          )
        ),
        # Why: Fit H2 once for this human proxy and window.
        targets::tar_target_raw(
          name = name_fit,
          command = rlang::expr(
            fit_h2_hvarpart_models(
              data_source = !!rlang::sym(name_run),
              human_predictor = !!unname(
                config_h2_proxies[["proxy_predictors"]][human_proxy]
              )
            )
          )
        )
      )
    }
  ) |>
  purrr::list_flatten()

#----------------------------------------------------------#
# 1. Define targets -----
#----------------------------------------------------------#

list(
  # - inputs ----
  # Why: Track the profile registry so profile edits rerun this pipeline.
  targets::tar_target(
    name = "file_h2_proxy_profiles",
    command = path_profiles,
    format = "file"
  ),
  # Why: Keep the H2 human-proxy profiles of the registry.
  targets::tar_target(
    name = "data_h2_proxy_profiles",
    command = load_analysis_profiles(file_h2_proxy_profiles) |>
      dplyr::filter(
        .data[["configuration_reference"]] ==
          config_h2_proxies[["configuration_reference"]],
        .data[["enabled"]]
      )
  ),
  # Why: Fingerprint the PAP store so new m2 values rerun this pipeline.
  targets::tar_target(
    name = "fingerprint_paps",
    command = compute_target_store_fingerprint(
      store = store_paps,
      target_names = c("data_m2_filtered", "data_m2_native"),
      runner = runner_data_preparation
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Load the reference-window m2 (2.0-8.5 ka) used by the main window.
  targets::tar_target(
    name = "data_m2_filtered",
    command = {
      fingerprint_paps

      load_target_store_value(
        store = store_paps,
        target_name = "data_m2_filtered",
        runner = runner_data_preparation
      )
    }
  ),
  # Why: Load the native-window m2 (0.5-8.5 ka) used by the extension.
  targets::tar_target(
    name = "data_m2_native",
    command = {
      fingerprint_paps

      load_target_store_value(
        store = store_paps,
        target_name = "data_m2_native",
        runner = runner_data_preparation
      )
    }
  ),
  # Why: Fingerprint the temporal-model inputs, whose records define the
  #   observed proxy values behind each predictor trend.
  targets::tar_target(
    name = "fingerprint_temporal_inputs",
    command = compute_target_store_fingerprint(
      store = store_temporal_inputs,
      target_names = "data_temporal_model",
      runner = runner_temporal
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Keep the observed human-proxy values of the predictor models, so
  #   windows and constant groups are read from the records that were
  #   modelled.
  targets::tar_target(
    name = "data_h2_proxy_observed",
    command = {
      fingerprint_temporal_inputs

      load_target_store_value(
        store = store_temporal_inputs,
        target_name = "data_temporal_model",
        runner = runner_temporal
      ) |>
        dplyr::filter(
          .data[["variable"]] %in% config_h2_proxies[["proxy_predictors"]]
        ) |>
        dplyr::transmute(
          dataset_id = as.character(.data[["dataset_id"]]),
          region = .data[["region"]],
          climatezone = .data[["climatezone"]],
          proxy = names(config_h2_proxies[["proxy_predictors"]])[
            match(
              .data[["variable"]],
              config_h2_proxies[["proxy_predictors"]]
            )
          ],
          support = config_h2_proxies[["support"]],
          age_bp = .data[["age"]],
          value_transformed = .data[["value"]]
        )
    }
  ),
  # Why: Fingerprint the temporal exports so new predictor trends rerun this
  #   pipeline.
  targets::tar_target(
    name = "fingerprint_temporal_exports",
    command = compute_target_store_fingerprint(
      store = store_temporal_exports,
      target_names = "data_temporal_model_predictions",
      runner = runner_temporal
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Load the predicted climate and human-proxy trends per group.
  targets::tar_target(
    name = "data_h2_proxy_predictions",
    command = {
      fingerprint_temporal_exports

      load_target_store_value(
        store = store_temporal_exports,
        target_name = "data_temporal_model_predictions",
        runner = runner_temporal
      ) |>
        dplyr::filter(
          .data[["variable"]] %in% c(
            config_h2_proxies[["climate_candidates"]],
            config_h2_proxies[["proxy_predictors"]]
          )
        )
    }
  ),
  # Why: Fingerprint the temporal evaluations so the exported fit
  #   diagnostics follow every new evaluation.
  targets::tar_target(
    name = "fingerprint_temporal_evaluation",
    command = compute_target_store_fingerprint(
      store = store_temporal_evaluation,
      target_names = "table_temporal_model_evaluations",
      runner = runner_temporal
    ),
    cue = targets::tar_cue(mode = "always")
  ),
  # Why: Record the predictor models whose evaluation failed but which were
  #   accepted for prediction, so their groups can be flagged.
  targets::tar_target(
    name = "data_h2_proxy_accepted_models",
    command = data_h2_proxy_predictions |>
      dplyr::filter(.data[["is_evaluation_failure_accepted"]]) |>
      dplyr::distinct(
        dplyr::across(dplyr::all_of(c(
          "model_id", "variable", "region", "climatezone"
        )))
      ) |>
      dplyr::arrange(.data[["model_id"]])
  ),
  # Why: Export the convergence and LOO diagnostics of every human-proxy
  #   predictor model from the evaluated lifecycle table, with the models
  #   accepted for prediction despite a failed evaluation marked.
  targets::tar_target(
    name = "table_h2_proxy_fit_diagnostics",
    command = {
      fingerprint_temporal_evaluation

      RUtilpol::get_latest_file(
        file_name = "general_model_config_table",
        dir = file.path(data_storage_path, "Temporal_models"),
        verbose = FALSE
      ) |>
        dplyr::filter(
          .data[["variable"]] %in% config_h2_proxies[["proxy_predictors"]]
        ) |>
        dplyr::select(
          dplyr::all_of(c(
            "model_id", "variable", "region", "climatezone", "family_key",
            "formula_text", "is_model_eligible", "ineligibility_reason",
            "n_records", "seed_attempt", "last_run_date", "last_run_seed",
            "last_run_time", "last_run_rhat_test_pass", "last_run_rhat_q90",
            "last_run_rhat_max", "last_run_neff_ratio_min",
            "last_run_divergent_transitions",
            "last_run_max_treedepth_transitions", "last_run_loo_test_pass",
            "last_run_loo_test_value", "need_to_run", "need_to_be_evaluated",
            "prediction_written"
          ))
        ) |>
        dplyr::mutate(
          is_evaluation_failure_accepted = .data[["model_id"]] %in%
            data_h2_proxy_accepted_models[["model_id"]]
        ) |>
        dplyr::arrange(
          .data[["variable"]], .data[["region"]], .data[["climatezone"]]
        )
    }
  ),
  # - windows, observed variation, and the shared climate block ----
  # Why: Resolve the main and native window of every profile.
  targets::tar_target(
    name = "data_h2_proxy_windows",
    command = prepare_h2_human_proxy_windows(
      data_profiles = data_h2_proxy_profiles,
      data_values = data_h2_proxy_observed,
      main_window = config_h2_proxies[["main_window"]],
      response_window = config_h2_proxies[["response_window"]],
      proxy_predictors = config_h2_proxies[["proxy_predictors"]]
    )
  ),
  # Why: Flag groups whose observed proxy is constant in a window; such a
  #   group cannot be estimated for that proxy.
  targets::tar_target(
    name = "data_h2_proxy_variation",
    command = summarise_human_proxy_group_variation(
      data_values = data_h2_proxy_observed,
      data_record_groups = data_h2_proxy_observed |>
        dplyr::distinct(
          dplyr::across(dplyr::all_of(c("dataset_id", "region", "climatezone")))
        ),
      data_windows = data_h2_proxy_windows,
      support = config_h2_proxies[["support"]]
    )
  ),
  # Why: Build the climate-only design of every window and group once.
  targets::tar_target(
    name = "data_h2_climate_units",
    command = prepare_h2_climate_units(
      data_predictors = data_h2_proxy_predictions,
      list_m2 = list(
        common_cohort = data_m2_filtered,
        native = data_m2_native
      ),
      data_windows = data_h2_proxy_windows,
      climate_predictors = config_h2_proxies[["climate_candidates"]]
    )
  ),
  # Why: Select the climate predictors once per unit, before any human proxy
  #   is attached, with the response-free filter used by H1.
  targets::tar_target(
    name = "data_h2_climate_selection",
    command = select_shared_climate_predictors(
      data_units = data_h2_climate_units,
      unit_columns = c("age_window", "window_id", "region", "climatezone"),
      data_col = "data_merge",
      climate_candidates = config_h2_proxies[["climate_candidates"]],
      max_cor = config_h2_proxies[["max_cor"]],
      max_vif = config_h2_proxies[["max_vif"]]
    )
  ),
  # Why: Check that m2 of the native window equals the reference m2 at the
  #   shared ages, so the extension does not change the main-window response.
  targets::tar_target(
    name = "table_h2_m2_overlap_check",
    command = data_m2_native |>
      dplyr::select(
        dplyr::all_of(c("region", "climatezone")),
        m2_native = "m2"
      ) |>
      dplyr::full_join(
        data_m2_filtered |>
          dplyr::select(
            dplyr::all_of(c("region", "climatezone")),
            m2_reference = "m2"
          ),
        by = dplyr::join_by("region", "climatezone")
      ) |>
      dplyr::mutate(
        vec_ages_shared = purrr::map2(
          .x = .data[["m2_native"]],
          .y = .data[["m2_reference"]],
          .f = ~ intersect(colnames(.x), colnames(.y))
        ),
        n_ages_shared = lengths(.data[["vec_ages_shared"]]),
        list_shared = purrr::pmap(
          .l = list(
            .data[["m2_native"]],
            .data[["m2_reference"]],
            .data[["vec_ages_shared"]]
          ),
          .f = function(mat_native, mat_reference, vec_ages) {
            # m2 is stored as a lower triangle with NA above the diagonal.
            list(
              native = as.matrix(mat_native)[vec_ages, vec_ages, drop = FALSE],
              reference = as.matrix(mat_reference)[
                vec_ages, vec_ages,
                drop = FALSE
              ]
            )
          }
        ),
        is_same_missing_pattern = purrr::map_lgl(
          .x = .data[["list_shared"]],
          .f = ~ identical(is.na(.x[["native"]]), is.na(.x[["reference"]]))
        ),
        max_abs_difference = purrr::map_dbl(
          .x = .data[["list_shared"]],
          .f = ~ {
            vec_difference <-
              abs(.x[["native"]] - .x[["reference"]])

            if (
              all(is.na(vec_difference))
            ) {
              NA_real_
            } else {
              max(vec_difference, na.rm = TRUE)
            }
          }
        ),
        is_equal = .data[["is_same_missing_pattern"]] &
          .data[["max_abs_difference"]] <= config_h2_proxies[["m2_tolerance"]]
      ) |>
      dplyr::select(
        dplyr::all_of(c(
          "region", "climatezone", "n_ages_shared", "is_same_missing_pattern",
          "max_abs_difference", "is_equal"
        ))
      ) |>
      dplyr::arrange(.data[["region"]], .data[["climatezone"]])
  ),
  # - per-profile runs ----
  list_profile_targets,
  # - estimability, importance, and common groups ----
  # Why: Collect the fits of every profile for the cross-run summaries.
  targets::tar_target_raw(
    name = "data_h2_proxy_fits",
    command = rlang::expr(
      dplyr::bind_rows(
        !!!rlang::syms(data_h2_profiles_declared[["name_fit"]])
      )
    )
  ),
  # Why: Extract the HVarPart contributions of every fitted group.
  targets::tar_target(
    name = "data_h2_proxy_importance",
    command = compute_hvarpart_importance(
      data_source = data_h2_proxy_fits |>
        dplyr::select(
          dplyr::all_of(c("profile_id", "region", "climatezone", "varhp"))
        ),
      id_cols = c("profile_id", "region", "climatezone")
    )
  ),
  # Why: Record, per profile and group, the design, the fit, whether the
  #   group enters the decision metric, and whether it uses a predictor model
  #   accepted despite a failed evaluation.
  targets::tar_target(
    name = "table_h2_proxy_status",
    command = data_h2_proxy_fits |>
      dplyr::select(
        dplyr::all_of(c(
          "profile_id", "human_proxy", "human_predictor", "age_window",
          "window_id", "region", "climatezone", "n_ages", "climate_set",
          "is_constant_observed_proxy", "is_estimable_design",
          "design_exclusion_reason", "fit_error"
        ))
      ) |>
      dplyr::left_join(
        data_h2_proxy_importance |>
          dplyr::summarise(
            is_importance_eligible = all(.data[["is_importance_eligible"]]),
            .by = dplyr::all_of(c("profile_id", "region", "climatezone"))
          ),
        by = dplyr::join_by("profile_id", "region", "climatezone")
      ) |>
      dplyr::mutate(
        is_estimable = .data[["is_estimable_design"]] &
          dplyr::coalesce(.data[["is_importance_eligible"]], FALSE)
      ) |>
      add_human_proxy_accepted_model_flag(
        data_accepted_models = data_h2_proxy_accepted_models,
        climate_predictors = config_h2_proxies[["climate_candidates"]]
      ) |>
      dplyr::arrange(
        .data[["profile_id"]], .data[["region"]], .data[["climatezone"]]
      )
  ),
  # Why: Keep, per window, the groups estimable for every proxy, so the
  #   proxies are compared on identical groups.
  targets::tar_target(
    name = "table_h2_proxy_common_groups",
    command = select_human_proxy_common_groups(
      data_status = table_h2_proxy_status
    )
  ),
  # - decision metrics and outcome table ----
  # Why: Compute the human-minus-climate allocation with its stratified
  #   bootstrap interval per profile, on the common groups and on all
  #   estimable groups of the profile, and, as a sensitivity check, on the
  #   same sets without groups that use an accepted failing predictor model.
  targets::tar_target(
    name = "data_h2_proxy_metrics",
    command = tidyr::expand_grid(
      profile_id = data_h2_proxy_profiles[["profile_id"]],
      group_set = c(
        "common_groups", "all_estimable_groups",
        "common_groups_converged", "all_estimable_groups_converged"
      )
    ) |>
      dplyr::mutate(
        result = purrr::map2(
          .x = .data[["profile_id"]],
          .y = .data[["group_set"]],
          .f = ~ {
            data_status_profile <-
              filter_human_proxy_group_set(
                data_status = table_h2_proxy_status,
                data_common_groups = table_h2_proxy_common_groups,
                group_set = .y
              ) |>
              dplyr::filter(.data[["profile_id"]] == .x)

            summarise_h2_human_proxy_decision_metric(
              data_importance = data_h2_proxy_importance |>
                dplyr::semi_join(
                  data_status_profile,
                  by = dplyr::join_by("profile_id", "region", "climatezone")
                ) |>
                dplyr::select(
                  dplyr::all_of(c(
                    "region", "climatezone", "predictor", "individual"
                  ))
                ),
              n_bootstrap = config_h2_proxies[["n_bootstrap"]],
              seed = config_h2_proxies[["seed"]]
            )
          }
        )
      )
  ),
  # Why: Publish one row per profile, group set, and allocation profile.
  targets::tar_target(
    name = "table_h2_proxy_metrics",
    command = data_h2_proxy_metrics |>
      dplyr::mutate(metric = purrr::map(.data[["result"]], "metric")) |>
      dplyr::select(-dplyr::all_of("result")) |>
      tidyr::unnest(cols = dplyr::all_of("metric")) |>
      dplyr::left_join(
        data_h2_proxy_windows,
        by = dplyr::join_by("profile_id")
      ) |>
      dplyr::transmute(
        analysis = "h2",
        profile_id = .data[["profile_id"]],
        human_proxy = .data[["human_proxy"]],
        human_predictor = .data[["human_predictor"]],
        age_window = .data[["age_window"]],
        window_id = .data[["window_id"]],
        group_set = .data[["group_set"]],
        profile = .data[["profile"]],
        estimate = .data[["pooled_difference"]],
        lwr_95 = .data[["lwr_95"]],
        upr_95 = .data[["upr_95"]],
        mean_difference = .data[["mean_difference"]],
        n_units = .data[["n_units"]],
        n_human_greater = .data[["n_human_greater"]],
        n_bootstrap = .data[["n_bootstrap"]],
        n_failed_replicates = .data[["n_failed_replicates"]]
      ) |>
      dplyr::arrange(
        .data[["group_set"]], .data[["human_proxy"]],
        .data[["age_window"]], .data[["profile"]]
      )
  ),
  # Why: Publish the group-level human and climate contributions behind
  #   every metric.
  targets::tar_target(
    name = "table_h2_proxy_group_contributions",
    command = data_h2_proxy_metrics |>
      dplyr::mutate(units = purrr::map(.data[["result"]], "units")) |>
      dplyr::select(-dplyr::all_of("result")) |>
      tidyr::unnest(cols = dplyr::all_of("units"))
  ),
  # Why: Classify the common-group metrics and build the outcome table: one
  #   row per proxy, one column per window.
  targets::tar_target(
    name = "output_h2_proxy_outcome_table",
    command = summarise_human_proxy_outcome_table(
      data_metrics = table_h2_proxy_metrics |>
        dplyr::filter(.data[["group_set"]] == "common_groups"),
      headline_profile = config_h2_proxies[["headline_profile"]],
      row_columns = c("analysis", "human_proxy"),
      table_columns = "age_window",
      group_columns = "analysis"
    )
  ),
  # Why: Publish the classified metrics with their headline classes.
  targets::tar_target(
    name = "table_h2_proxy_outcome_summary",
    command = output_h2_proxy_outcome_table[["summary"]]
  ),
  # Why: Publish the H2 outcome table per human proxy.
  targets::tar_target(
    name = "table_h2_proxy_outcome_table",
    command = output_h2_proxy_outcome_table[["table"]]
  ),
  # - exports ----
  # Why: Write the H2 per-proxy tables for reporting.
  targets::tar_target(
    name = "files_h2_proxy_tables",
    command = {
      list_tables <-
        list(
          h2_human_proxies__outcome_table = table_h2_proxy_outcome_table,
          h2_human_proxies__outcome_summary = table_h2_proxy_outcome_summary,
          h2_human_proxies__metrics = table_h2_proxy_metrics,
          h2_human_proxies__group_contributions =
            table_h2_proxy_group_contributions,
          h2_human_proxies__status = table_h2_proxy_status,
          h2_human_proxies__common_groups = table_h2_proxy_common_groups,
          h2_human_proxies__windows = data_h2_proxy_windows,
          h2_human_proxies__observed_variation = data_h2_proxy_variation,
          h2_human_proxies__climate_selection = data_h2_climate_selection |>
            dplyr::select(-dplyr::all_of("selection_audit")),
          h2_human_proxies__m2_overlap_check = table_h2_m2_overlap_check
        )

      vec_paths <-
        file.path(path_tables, stringr::str_c(names(list_tables), ".csv")) |>
        rlang::set_names(names(list_tables))

      save_collinearity_managed_hvarpart_tables(list_tables, vec_paths)
    },
    format = "file"
  ),
  # Why: Write the fit diagnostics of every human-proxy predictor model.
  targets::tar_target(
    name = "file_h2_proxy_fit_diagnostics",
    command = save_collinearity_managed_hvarpart_tables(
      list(fit_diagnostics = table_h2_proxy_fit_diagnostics),
      c(fit_diagnostics = path_fit_diagnostics)
    ),
    format = "file"
  )
)
