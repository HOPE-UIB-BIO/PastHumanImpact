#' @title Fit single-proxy temporal H1 models on a set of records
#' @description
#' Rebuild the region-by-age units of single-proxy temporal H1 from a given
#' set of record histories and fit them exactly as the time-slice run
#' pipeline does: climate selected once per unit without the response,
#' the profile's human block attached, one spatially controlled HVarPart
#' model per unit, and the estimable human, climate, and space compositions.
#' Used to refit temporal H1 on a record subset, for example the records
#' retained under two pollen-count filters.
#' @param data_record_units
#' Record histories of one window with columns `dataset_id` and `data_merge`
#' (as in `data_h1_proxy_record_units` of the single-proxy inputs).
#' @param data_meta
#' Record metadata with columns `dataset_id`, `lat`, `long`, and `region`.
#' @param data_specification
#' One-row model specification of a time-slice profile (as in
#' `data_h1_proxy_specifications`), with `analytical_unit`, `age_min_bp`,
#' and `age_max_bp`.
#' @param config
#' Single-proxy H1 settings (`h1_proxy_config`) with `climate_candidates`,
#' `max_cor`, `max_vif`, `seed`, `permutations`, `alpha`,
#' `min_unique_locations`, `min_spatial_residual_df`, and
#' `spatial_distances_km`.
#' @param response_vars
#' Character vector of response columns.
#' @param slice_set
#' Character scalar label of the unit set, stored with the units and the
#' climate selection.
#' @return
#' A list with `units` (`slice_set`, `region`, `age`, `n_samples`),
#' `climate` (the shared climate selection per unit), `climate_used` (the
#' climate set and status of every fitted design), `status` (one row per
#' unit), `compositions` (long human, climate, and space compositions of
#' every unit), and `estimable_units` (the compositions of the estimable
#' units, as used by `summarise_human_proxy_temporal_decision_metric()`).
#' @details
#' Units outside the specification's age window are dropped before the
#' climate selection. Records without the human proxy at an age are removed
#' from that unit, as in the run pipeline. The function stops with an error
#' if any model fit returns an error message.
#' @examples
#' \dontrun{
#' fit_human_proxy_time_slice_models(
#'   data_record_units = record_units,
#'   data_meta = meta,
#'   data_specification = specification,
#'   config = h1_proxy_config,
#'   response_vars = h1_proxy_response_variables,
#'   slice_set = "shared_records"
#' )
#' }
fit_human_proxy_time_slice_models <- function(
  data_record_units,
  data_meta,
  data_specification,
  config,
  response_vars,
  slice_set
) {
  vec_config_names <-
    c(
      "climate_candidates", "max_cor", "max_vif", "seed", "permutations",
      "alpha", "min_unique_locations", "min_spatial_residual_df",
      "spatial_distances_km"
    )

  assertthat::assert_that(
    is.data.frame(data_record_units),
    all(c("dataset_id", "data_merge") %in% names(data_record_units)),
    is.data.frame(data_meta),
    all(c("dataset_id", "lat", "long", "region") %in% names(data_meta)),
    is.data.frame(data_specification),
    nrow(data_specification) == 1L,
    all(c("analytical_unit", "age_min_bp", "age_max_bp") %in%
      names(data_specification)),
    is.list(config),
    all(vec_config_names %in% names(config)),
    is.character(response_vars),
    length(response_vars) > 0L,
    assertthat::is.string(slice_set),
    msg = "Time-slice refit inputs do not satisfy the contract."
  )

  assertthat::assert_that(
    identical(
      dplyr::pull(data_specification, "analytical_unit"),
      "time_slice"
    ),
    msg = "Time-slice refit inputs do not satisfy the contract: the profile
      must be a time-slice profile."
  )

  age_min_bp <-
    dplyr::pull(data_specification, "age_min_bp")

  age_max_bp <-
    dplyr::pull(data_specification, "age_max_bp")

  # Units are built as in the single-proxy inputs pipeline and restricted
  #   to the profile window as in the time-slice run pipeline.
  data_units <-
    prepare_hvarpart_timebin_data(
      data_source = data_record_units |>
        dplyr::select(dplyr::all_of(c("dataset_id", "data_merge"))),
      data_meta = data_meta
    ) |>
    dplyr::mutate(slice_set = slice_set) |>
    dplyr::relocate(dplyr::all_of("slice_set")) |>
    dplyr::filter(
      .data[["age"]] >= age_min_bp,
      .data[["age"]] <= age_max_bp
    ) |>
    dplyr::arrange(.data[["region"]], .data[["age"]])

  data_climate <-
    select_shared_climate_predictors(
      data_units = data_units,
      unit_columns = c("slice_set", "region", "age"),
      climate_candidates = config[["climate_candidates"]],
      max_cor = config[["max_cor"]],
      max_vif = config[["max_vif"]]
    )

  data_designs <-
    prepare_shared_climate_hvarpart_designs(
      data_units = data_units |>
        dplyr::select(dplyr::all_of(c("region", "age", "data_merge"))),
      data_climate_selection = data_climate |>
        dplyr::select(-dplyr::all_of("slice_set")),
      model_specifications = data_specification,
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

  n_errors <-
    data_fits |>
    dplyr::filter(!is.na(.data[["error_message"]])) |>
    nrow()

  if (
    n_errors > 0L
  ) {
    cli::cli_abort(
      c(
        "HVarPart model errors occurred in {n_errors} time-slice unit{?s}.",
        "i" = "Unit set: {.val {slice_set}}."
      )
    )
  }

  res_summary <-
    summarise_local_spatial_hvarpart_models(data_results = data_fits)

  data_compositions <-
    prepare_spatial_hvarpart_composition(
      data_components = res_summary[["components"]] |>
        dplyr::select(-dplyr::all_of("model_id")),
      data_status = res_summary[["status"]] |>
        dplyr::select(-dplyr::all_of("model_id"))
    )

  data_estimable <-
    filter_estimable_spatial_compositions(
      data_composition = data_compositions
    )

  res <-
    list(
      units = data_units |>
        dplyr::select(
          dplyr::all_of(c("slice_set", "region", "age", "n_samples"))
        ),
      climate = data_climate,
      climate_used = data_designs |>
        dplyr::select(
          dplyr::all_of(c(
            "region", "age", "climate_set", "selection_status",
            "n_rows_without_human"
          ))
        ),
      status = res_summary[["status"]],
      compositions = data_compositions,
      estimable_units = data_estimable
    )

  return(res)
}
