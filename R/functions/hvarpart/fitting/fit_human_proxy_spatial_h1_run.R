#' @title Fit one single-proxy spatial H1 run
#' @description
#' Fit the time-controlled HVarPart model of every record of one run with
#' the shared climate selection and aggregate the record balances into the
#' spatial H1 decision metric, following the single-proxy spatial H1
#' pipeline step by step.
#' @param data_record_units
#' Record units with columns `window_id`, `dataset_id`, and `data_merge`
#' (`data_h1_proxy_record_units` or a copy with extra proxy columns).
#' @param data_record_climate
#' Shared climate selection per window and record
#' (`data_h1_proxy_record_climate`).
#' @param data_meta
#' Record metadata with `dataset_id`, `region`, `climatezone`, `long`, and
#' `lat` (`data_h1_proxy_meta`).
#' @param specification
#' One-row run specification from `build_human_proxy_h1_specifications()`
#' with `analytical_unit == "within_dataset"`.
#' @param response_vars
#' Character vector of PAP response columns.
#' @param config
#' Settings list in the contract of `h1_proxy_config`: `seed`,
#' `permutations`, `alpha`, `min_unique_ages`, `min_temporal_residual_df`,
#' `temporal_distances_years`, `min_unique_locations`,
#' `min_spatial_residual_df`, `spatial_distances_km`, `n_bootstrap`,
#' `max_cor`, and `max_vif`.
#' @return
#' A named list: `status`, `components`, `unique_adjusted_r2`, and
#' `residual_moran` of the record models; `balance_records` and
#' `estimable_units`; `climate_used`; and `metric`, `estimates`, and
#' `moran_diagnostics` of the decision metric. Tables carry `profile_id`;
#' `metric` also carries `analysis`, `human_proxy`, `proxy_support`,
#' `age_window`, and `window_id`.
#' @details
#' Records are those of the specification's window; records whose human
#' block is missing stay in the run and receive an explicit status. The
#' function stops with an error when any record model fails, as the
#' pipeline does.
#' @examples
#' \dontrun{
#' fit_human_proxy_spatial_h1_run(
#'   units, climate, meta, specification, response_vars, config
#' )
#' }
fit_human_proxy_spatial_h1_run <- function(
  data_record_units,
  data_record_climate,
  data_meta,
  specification,
  response_vars,
  config
) {
  vec_config <-
    c(
      "seed", "permutations", "alpha", "min_unique_ages",
      "min_temporal_residual_df", "temporal_distances_years",
      "min_unique_locations", "min_spatial_residual_df",
      "spatial_distances_km", "n_bootstrap", "max_cor", "max_vif"
    )

  assertthat::assert_that(
    is.data.frame(data_record_units),
    all(c("window_id", "dataset_id", "data_merge") %in%
      names(data_record_units)),
    is.data.frame(data_record_climate),
    all(c("window_id", "dataset_id") %in% names(data_record_climate)),
    is.data.frame(data_meta),
    is.data.frame(specification),
    nrow(specification) == 1L,
    all(c("model_id", "analytical_unit", "window_id", "human_proxy",
      "proxy_support", "age_window") %in% names(specification)),
    identical(
      dplyr::pull(specification, "analytical_unit"),
      "within_dataset"
    ),
    is.character(response_vars),
    length(response_vars) > 0L,
    is.list(config),
    all(vec_config %in% names(config)),
    msg = "Spatial H1 run inputs do not satisfy the contract."
  )

  profile_id <-
    dplyr::pull(specification, "model_id")

  window_id <-
    dplyr::pull(specification, "window_id")

  data_units <-
    data_record_units |>
    dplyr::filter(.data[["window_id"]] == .env[["window_id"]])

  data_climate <-
    data_record_climate |>
    dplyr::semi_join(
      data_units,
      by = dplyr::join_by("window_id", "dataset_id")
    )

  data_designs <-
    prepare_shared_climate_hvarpart_designs(
      data_units = data_units |>
        dplyr::select(dplyr::all_of(c("dataset_id", "data_merge"))),
      data_climate_selection = data_climate |>
        dplyr::select(-dplyr::all_of("window_id")),
      model_specifications = specification,
      unit_columns = "dataset_id",
      drop_rows_without_human = FALSE,
      max_cor = config[["max_cor"]],
      max_vif = config[["max_vif"]]
    )

  data_fits <-
    fit_local_temporal_hvarpart_models(
      data_designs = data_designs,
      response_vars = response_vars,
      seed = config[["seed"]],
      min_unique_ages = config[["min_unique_ages"]],
      min_residual_df = config[["min_temporal_residual_df"]],
      distance_years = config[["temporal_distances_years"]],
      permutations = config[["permutations"]]
    )

  if (
    any(!is.na(data_fits[["error_message"]]))
  ) {
    cli::cli_abort(
      "HVarPart model errors occurred in run {.val {profile_id}}."
    )
  }

  list_summary <-
    summarise_local_temporal_hvarpart_models(
      data_results = data_fits,
      analysis_prefix = "spatial_h1_human_proxy"
    )

  data_balance_records <-
    prepare_time_controlled_importance_records(
      data_components = list_summary[["components"]],
      data_status = list_summary[["status"]],
      data_meta = data_meta
    ) |>
    dplyr::mutate(profile_id = profile_id, .before = 1L)

  data_estimable <-
    filter_estimable_balance_records(
      data_records = data_balance_records
    )

  list_metric <-
    fit_human_proxy_spatial_decision_metric(
      data_records = data_estimable,
      n_bootstrap = config[["n_bootstrap"]],
      seed = config[["seed"]],
      permutations = config[["permutations"]],
      alpha = config[["alpha"]],
      min_unique_locations = config[["min_unique_locations"]],
      min_residual_df = config[["min_spatial_residual_df"]],
      distance_km = config[["spatial_distances_km"]]
    )

  data_metric <-
    list_metric[["metric"]] |>
    dplyr::mutate(
      profile_id = profile_id,
      analysis = "spatial_h1",
      human_proxy = dplyr::pull(specification, "human_proxy"),
      proxy_support = dplyr::pull(specification, "proxy_support"),
      age_window = dplyr::pull(specification, "age_window"),
      window_id = window_id,
      .before = 1L
    )

  data_climate_used <-
    data_designs |>
    dplyr::mutate(
      profile_id = profile_id,
      window_id = window_id
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "profile_id", "window_id", "dataset_id", "climate_set",
        "selection_status", "n_rows_without_human"
      ))
    )

  res <-
    list(
      status = list_summary[["status"]] |>
        dplyr::mutate(profile_id = profile_id, .before = 1L),
      components = list_summary[["components"]] |>
        dplyr::mutate(profile_id = profile_id, .before = 1L),
      unique_adjusted_r2 = list_summary[["unique_adjusted_r2"]] |>
        dplyr::mutate(profile_id = profile_id, .before = 1L),
      residual_moran = list_summary[["residual_moran"]] |>
        dplyr::mutate(profile_id = profile_id, .before = 1L),
      balance_records = data_balance_records,
      estimable_units = data_estimable,
      climate_used = data_climate_used,
      metric = data_metric,
      estimates = list_metric[["estimates"]] |>
        dplyr::mutate(profile_id = profile_id, .before = 1L),
      moran_diagnostics = list_metric[["moran_diagnostics"]] |>
        dplyr::mutate(profile_id = profile_id, .before = 1L)
    )

  return(res)
}
