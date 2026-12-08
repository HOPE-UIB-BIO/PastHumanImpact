#' @title Fit one single-proxy temporal H1 run
#' @description
#' Fit the spatially controlled HVarPart model of every region-by-age unit
#' of one run with the shared climate selection and pool the unit
#' compositions into the temporal H1 decision metric, following the
#' single-proxy temporal H1 pipeline step by step.
#' @param data_slice_units
#' Region-by-age units with columns `slice_set`, `region`, `age`, and
#' `data_merge` (`data_h1_proxy_slice_units` or a copy with extra proxy
#' columns).
#' @param data_slice_climate
#' Shared climate selection per slice set and unit
#' (`data_h1_proxy_slice_climate`).
#' @param specification
#' One-row run specification from `build_human_proxy_h1_specifications()`
#' with `analytical_unit == "time_slice"`.
#' @param response_vars
#' Character vector of PAP response columns.
#' @param config
#' Settings list in the contract of `h1_proxy_config`: `seed`,
#' `permutations`, `alpha`, `min_unique_locations`,
#' `min_spatial_residual_df`, `spatial_distances_km`, `n_bootstrap`,
#' `temporal_block_length`, `common_slice_set`, `native_slice_set`,
#' `max_cor`, and `max_vif`.
#' @return
#' A named list: `status`, `selection` (dbMEM selection), `components`,
#' `unique_adjusted_r2`, `residual_moran`, and `remaining_spatial_test` of
#' the unit models; `compositions` and `estimable_units`; `climate_used`; and
#' `metric` and `units` of the decision metric. Tables carry `profile_id`;
#' `metric` also carries `analysis`, `human_proxy`, `proxy_support`,
#' `age_window`, and `window_id`.
#' @details
#' Units come from the common-cohort slice set for the common window and
#' from the all-records slice set otherwise, limited to the ages of the
#' specification. Records without the proxy at an age are removed from that
#' unit before fitting. The function stops with an error when any unit
#' model fails, as the pipeline does.
#' @examples
#' \dontrun{
#' fit_human_proxy_temporal_h1_run(
#'   units, climate, specification, response_vars, config
#' )
#' }
fit_human_proxy_temporal_h1_run <- function(
  data_slice_units,
  data_slice_climate,
  specification,
  response_vars,
  config
) {
  vec_config <-
    c(
      "seed", "permutations", "alpha", "min_unique_locations",
      "min_spatial_residual_df", "spatial_distances_km", "n_bootstrap",
      "temporal_block_length", "common_slice_set", "native_slice_set",
      "max_cor", "max_vif"
    )

  assertthat::assert_that(
    is.data.frame(data_slice_units),
    all(c("slice_set", "region", "age", "data_merge") %in%
      names(data_slice_units)),
    is.data.frame(data_slice_climate),
    all(c("slice_set", "region", "age") %in% names(data_slice_climate)),
    is.data.frame(specification),
    nrow(specification) == 1L,
    all(c("model_id", "analytical_unit", "window_id", "human_proxy",
      "proxy_support", "age_window", "age_min_bp", "age_max_bp") %in%
      names(specification)),
    identical(dplyr::pull(specification, "analytical_unit"), "time_slice"),
    is.character(response_vars),
    length(response_vars) > 0L,
    is.list(config),
    all(vec_config %in% names(config)),
    msg = "Temporal H1 run inputs do not satisfy the contract."
  )

  profile_id <-
    dplyr::pull(specification, "model_id")

  slice_set <-
    dplyr::if_else(
      dplyr::pull(specification, "age_window") == "common_cohort",
      config[["common_slice_set"]],
      config[["native_slice_set"]]
    )

  data_units <-
    data_slice_units |>
    dplyr::filter(
      .data[["slice_set"]] == .env[["slice_set"]],
      .data[["age"]] >= dplyr::pull(specification, "age_min_bp"),
      .data[["age"]] <= dplyr::pull(specification, "age_max_bp")
    )

  data_climate <-
    data_slice_climate |>
    dplyr::semi_join(
      data_units,
      by = dplyr::join_by("slice_set", "region", "age")
    )

  data_designs <-
    prepare_shared_climate_hvarpart_designs(
      data_units = data_units |>
        dplyr::select(dplyr::all_of(c("region", "age", "data_merge"))),
      data_climate_selection = data_climate |>
        dplyr::select(-dplyr::all_of("slice_set")),
      model_specifications = specification,
      unit_columns = c("region", "age"),
      drop_rows_without_human = TRUE,
      max_cor = config[["max_cor"]],
      max_vif = config[["max_vif"]]
    )

  data_fits <-
    fit_local_spatial_hvarpart_models(
      data_designs = data_designs,
      response_vars = response_vars,
      seed = config[["seed"]],
      permutations = config[["permutations"]],
      alpha = config[["alpha"]],
      min_unique_locations = config[["min_unique_locations"]],
      min_residual_df = config[["min_spatial_residual_df"]],
      distance_km = config[["spatial_distances_km"]]
    )

  if (
    any(!is.na(data_fits[["error_message"]]))
  ) {
    cli::cli_abort(
      "HVarPart model errors occurred in run {.val {profile_id}}."
    )
  }

  list_summary <-
    summarise_local_spatial_hvarpart_models(
      data_results = data_fits
    )

  data_compositions <-
    prepare_spatial_hvarpart_composition(
      data_components = list_summary[["components"]] |>
        dplyr::select(-dplyr::all_of("model_id")),
      data_status = list_summary[["status"]] |>
        dplyr::select(-dplyr::all_of("model_id"))
    ) |>
    dplyr::mutate(profile_id = profile_id, .before = 1L)

  data_estimable <-
    filter_estimable_spatial_compositions(
      data_composition = data_compositions
    )

  list_metric <-
    summarise_human_proxy_temporal_decision_metric(
      data_composition = data_estimable,
      block_length = config[["temporal_block_length"]],
      n_bootstrap = config[["n_bootstrap"]],
      seed = config[["seed"]]
    )

  data_metric <-
    list_metric[["metric"]] |>
    dplyr::mutate(
      profile_id = profile_id,
      analysis = "temporal_h1",
      human_proxy = dplyr::pull(specification, "human_proxy"),
      proxy_support = dplyr::pull(specification, "proxy_support"),
      age_window = dplyr::pull(specification, "age_window"),
      window_id = dplyr::pull(specification, "window_id"),
      .before = 1L
    )

  data_climate_used <-
    data_designs |>
    dplyr::mutate(
      profile_id = profile_id,
      slice_set = slice_set
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "profile_id", "slice_set", "region", "age", "climate_set",
        "selection_status", "n_rows_without_human"
      ))
    )

  list_tables <-
    c(
      "status", "selection", "components", "unique_adjusted_r2",
      "residual_moran", "remaining_spatial_test"
    ) |>
    rlang::set_names() |>
    purrr::map(
      .f = ~ purrr::pluck(list_summary, .x, .default = tibble::tibble()) |>
        dplyr::mutate(profile_id = profile_id, .before = 1L)
    )

  res <-
    c(
      list_tables,
      list(
        compositions = data_compositions,
        estimable_units = data_estimable,
        climate_used = data_climate_used,
        metric = data_metric,
        units = list_metric[["units"]] |>
          dplyr::mutate(profile_id = profile_id, .before = 1L)
      )
    )

  return(res)
}
