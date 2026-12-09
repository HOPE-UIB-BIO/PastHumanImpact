#' @title Prepare analytical units for one single-proxy design sensitivity
#' @description
#' Copy the reference analytical units (record histories or region-by-age
#' units) under a variant-specific identifier and change their data as the
#' design variant requires, leaving the reference units unchanged.
#' @param data_units
#' Data frame with the identifier column, a list column of unit data, and
#' optionally `n_samples`.
#' @param id_column
#' Name of the identifier column that is prefixed with the variant
#' (`window_id` for record units, `slice_set` for region-by-age units).
#' @param design_variant
#' One of `"climate_principal_components"`, `"proxy_rank_within_unit"`,
#' `"proxy_log_half_min_positive"`, `"proxy_log_hyde_fixed_floor"`, or
#' `"hyde_layer_ages"`.
#' @param human_columns
#' Character vector of proxy columns transformed by the proxy variants.
#' @param climate_candidates
#' Character vector of climate columns used by the component variant.
#' @param data_col
#' Name of the list column. Default `"data_merge"`.
#' @param log_offsets
#' Data frame with columns `column` and `offset` (for example the output of
#' `compute_human_proxy_log_offsets()`); required for the two log variants,
#' which differ only in the offsets they are given.
#' @param layer_ages_bp
#' Numeric vector of ages kept by `"hyde_layer_ages"`.
#' @param min_variance_explained
#' Share of climate variance the kept components must reach. Default 0.9.
#' @param pc_prefix
#' Prefix of the component columns. Default `"climate_pc_"`.
#' @return
#' `data_units` with `id_column` replaced by `<design_variant>__<value>` and
#' the unit data changed: climate components appended
#' (`prepare_climate_principal_component_columns()`), proxy columns ranked
#' within each unit or log-transformed
#' (`prepare_human_proxy_transformed_columns()`), or restricted to
#' `layer_ages_bp`: units with a unit-level `age` column (region-by-age
#' units) are kept or dropped by that age, otherwise the rows of each
#' unit's data are filtered by their `age` column. Units left without rows
#' are dropped and `n_samples` is updated when present.
#' @details
#' Every other column of `data_units` is kept unchanged.
#' @examples
#' \dontrun{
#' prepare_human_proxy_design_sensitivity_units(
#'   units, "window_id", "proxy_rank_within_unit", "kk10__spd_buffer",
#'   c("temp_annual", "prec_summer")
#' )
#' }
prepare_human_proxy_design_sensitivity_units <- function(
  data_units,
  id_column,
  design_variant,
  human_columns,
  climate_candidates,
  data_col = "data_merge",
  log_offsets = NULL,
  layer_ages_bp = NULL,
  min_variance_explained = 0.9,
  pc_prefix = "climate_pc_"
) {
  vec_variants <-
    c(
      "climate_principal_components",
      "proxy_rank_within_unit",
      "proxy_log_half_min_positive",
      "proxy_log_hyde_fixed_floor",
      "hyde_layer_ages"
    )

  vec_log_variants <-
    c("proxy_log_half_min_positive", "proxy_log_hyde_fixed_floor")

  assertthat::assert_that(
    is.data.frame(data_units),
    assertthat::is.string(id_column),
    assertthat::is.string(data_col),
    all(c(id_column, data_col) %in% names(data_units)),
    is.list(data_units[[data_col]]),
    assertthat::is.string(design_variant),
    design_variant %in% vec_variants,
    is.character(human_columns),
    is.character(climate_candidates),
    !(design_variant %in% vec_log_variants) ||
      is.data.frame(log_offsets),
    design_variant != "hyde_layer_ages" ||
      (is.numeric(layer_ages_bp) && length(layer_ages_bp) > 0L),
    msg = "Design-sensitivity unit inputs do not satisfy the contract."
  )

  data_units_kept <-
    if (
      identical(design_variant, "hyde_layer_ages") &&
        "age" %in% names(data_units)
    ) {
      data_units |>
        dplyr::filter(.data[["age"]] %in% layer_ages_bp)
    } else {
      data_units
    }

  list_data <-
    data_units_kept[[data_col]] |>
    purrr::map(
      .f = ~ switch(
        design_variant,
        climate_principal_components =
          prepare_climate_principal_component_columns(
            data_source = .x,
            climate_candidates = climate_candidates,
            min_variance_explained = min_variance_explained,
            column_prefix = pc_prefix
          ),
        proxy_rank_within_unit =
          prepare_human_proxy_transformed_columns(
            data_source = .x,
            human_columns = human_columns,
            transformation = "rank"
          ),
        proxy_log_half_min_positive = ,
        proxy_log_hyde_fixed_floor =
          prepare_human_proxy_transformed_columns(
            data_source = .x,
            human_columns = human_columns,
            transformation = "log_offset",
            log_offsets = log_offsets
          ),
        hyde_layer_ages = if (
          "age" %in% names(data_units_kept)
        ) {
          .x
        } else {
          .x |>
            dplyr::filter(.data[["age"]] %in% layer_ages_bp)
        }
      )
    )

  data_changed <-
    data_units_kept |>
    dplyr::mutate(
      "{id_column}" := stringr::str_c(
        design_variant, "__", .data[[id_column]]
      ),
      "{data_col}" := list_data
    ) |>
    dplyr::filter(
      purrr::map_int(.data[[data_col]], nrow) > 0L
    )

  res <-
    if (
      "n_samples" %in% names(data_changed)
    ) {
      data_changed |>
        dplyr::mutate(
          n_samples = purrr::map_int(.data[[data_col]], nrow)
        )
    } else {
      data_changed
    }

  return(res)
}
