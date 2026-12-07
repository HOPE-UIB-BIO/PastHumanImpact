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
#   groups estimable for every proxy and on all estimable groups of each run,
#   the same metrics without groups that use an accepted failing predictor
#   model, and the outcome table (main window on the common groups, native
#   window on each proxy's estimable groups).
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

vec_h2_table_names <-
  c(
    "outcome_table", "outcome_summary", "metrics", "group_contributions",
    "status", "common_groups", "windows", "observed_variation",
    "climate_selection", "m2_overlap_check"
  )

vec_h2_table_paths <-
  file.path(
    path_tables,
    stringr::str_c("h2_human_proxies__", vec_h2_table_names, ".csv")
  ) |>
  rlang::set_names(vec_h2_table_names)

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
    m2_tolerance = 1e-8,
    group_sets = c(
      "common_groups", "all_estimable_groups",
      "common_groups_converged", "all_estimable_groups_converged"
    ),
    # Outcome-table cells: the main window compares the proxies on the
    #   common groups; the extension uses each proxy's full data over its
    #   native window, that is, all groups estimable for that proxy.
    outcome_cells = tibble::tibble(
      age_window = c("common_cohort", "native"),
      group_set = c("common_groups", "all_estimable_groups")
    )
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
    .f = ~ list(
      # Why: Attach one human predictor to the shared climate block of the
      #   profile's window and flag the estimable groups.
      targets::tar_target_raw(
        name = ..3,
        command = rlang::expr(
          prepare_h2_human_proxy_run(
            data_predictors = data_h2_proxy_predictions,
            data_m2 = !!rlang::sym(..5),
            data_window = dplyr::filter(
              data_h2_proxy_windows,
              .data[["profile_id"]] == !!..1
            ),
            data_units = data_h2_climate_units,
            data_climate = data_h2_climate_selection,
            data_variation = data_h2_proxy_variation
          )
        )
      ),
      # Why: Fit H2 once for this human proxy and window.
      targets::tar_target_raw(
        name = ..4,
        command = rlang::expr(
          fit_h2_hvarpart_models(
            data_source = !!rlang::sym(..3),
            human_predictor = !!unname(
              config_h2_proxies[["proxy_predictors"]][..2]
            )
          )
        )
      )
    )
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

      prepare_h2_human_proxy_observed(
        data_temporal_model = load_target_store_value(
          store = store_temporal_inputs,
          target_name = "data_temporal_model",
          runner = runner_temporal
        ),
        proxy_predictors = config_h2_proxies[["proxy_predictors"]],
        support = config_h2_proxies[["support"]]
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

      summarise_human_proxy_fit_diagnostics(
        data_config = RUtilpol::get_latest_file(
          file_name = "general_model_config_table",
          dir = file.path(data_storage_path, "Temporal_models"),
          verbose = FALSE
        ),
        proxy_predictors = config_h2_proxies[["proxy_predictors"]],
        accepted_model_ids = data_h2_proxy_accepted_models[["model_id"]]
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
    command = compute_m2_overlap_check(
      data_m2_native = data_m2_native,
      data_m2_reference = data_m2_filtered,
      tolerance = config_h2_proxies[["m2_tolerance"]]
    )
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
    command = summarise_h2_human_proxy_status(
      data_fits = data_h2_proxy_fits,
      data_importance = data_h2_proxy_importance,
      data_accepted_models = data_h2_proxy_accepted_models,
      climate_predictors = config_h2_proxies[["climate_candidates"]]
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
    command = compute_h2_human_proxy_metrics(
      data_status = table_h2_proxy_status,
      data_common_groups = table_h2_proxy_common_groups,
      data_importance = data_h2_proxy_importance,
      profile_ids = data_h2_proxy_profiles[["profile_id"]],
      group_sets = config_h2_proxies[["group_sets"]],
      n_bootstrap = config_h2_proxies[["n_bootstrap"]],
      seed = config_h2_proxies[["seed"]]
    )
  ),
  # Why: Publish one row per profile, group set, and allocation profile.
  targets::tar_target(
    name = "table_h2_proxy_metrics",
    command = summarise_h2_human_proxy_metric_table(
      data_metrics = data_h2_proxy_metrics,
      data_windows = data_h2_proxy_windows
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
  # Why: Classify the metrics of the outcome-table cells (main window on the
  #   common groups, native window on all estimable groups) and build the
  #   outcome table: one row per proxy, one column per window.
  targets::tar_target(
    name = "output_h2_proxy_outcome_table",
    command = summarise_human_proxy_outcome_table(
      data_metrics = table_h2_proxy_metrics |>
        dplyr::semi_join(
          config_h2_proxies[["outcome_cells"]],
          by = dplyr::join_by("age_window", "group_set")
        ) |>
        dplyr::arrange(.data[["age_window"]]),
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
    command = save_collinearity_managed_hvarpart_tables(
      data_tables = list(
        outcome_table = table_h2_proxy_outcome_table,
        outcome_summary = table_h2_proxy_outcome_summary,
        metrics = table_h2_proxy_metrics,
        group_contributions = table_h2_proxy_group_contributions,
        status = table_h2_proxy_status,
        common_groups = table_h2_proxy_common_groups,
        windows = data_h2_proxy_windows,
        observed_variation = data_h2_proxy_variation,
        climate_selection = data_h2_climate_selection |>
          dplyr::select(-dplyr::all_of("selection_audit")),
        m2_overlap_check = table_h2_m2_overlap_check
      ),
      file_paths = vec_h2_table_paths
    ),
    format = "file"
  ),
  # Why: Write the fit diagnostics of every human-proxy predictor model.
  targets::tar_target(
    name = "file_h2_proxy_fit_diagnostics",
    command = save_collinearity_managed_hvarpart_tables(
      data_tables = list(fit_diagnostics = table_h2_proxy_fit_diagnostics),
      file_paths = c(fit_diagnostics = path_fit_diagnostics)
    ),
    format = "file"
  )
)
