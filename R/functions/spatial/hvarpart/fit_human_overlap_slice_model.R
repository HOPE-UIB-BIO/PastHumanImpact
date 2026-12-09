#' @title Fit one spatially controlled demography and land-use overlap model
#' @description
#' Fit the overlap model of one continental-group-by-age unit (temporal H1):
#' demography, land use, and climate as separate focal groups, with dbMEMs
#' selected conditional on all three groups as the structural control.
#' @param data_group
#' One continental-group-by-age data frame with one row per record.
#' @param response_vars
#' Character vector of response columns.
#' @param predictor_vars
#' Named list with exactly the groups `demography`, `land_use`, and
#' `climate`.
#' @param id_col
#' Record identifier column.
#' @param long_col
#' Longitude column.
#' @param lat_col
#' Latitude column.
#' @param permutations
#' Number of permutations for the dbMEM selection.
#' @param alpha
#' Significance threshold of the dbMEM selection.
#' @param min_unique_locations
#' Minimum number of unique locations for a dbMEM basis.
#' @param min_residual_df
#' Minimum residual degrees of freedom kept by the dbMEM selection.
#' @param seed
#' Integer random seed of the dbMEM selection.
#' @return
#' A list with `status`, `n_samples`, `design_rank`, `selection_status`,
#' `n_selected_dbmem`, `selected_dbmem` (character), `overlap_hvarpart`
#' (`NULL` unless estimated), and `total_adjusted_r_squared` (`NA` unless
#' estimated).
#' @details
#' Statuses follow `fit_spatial_hvarpart_group()`:
#' `"missing_predictor_group"` (a group without a non-constant finite
#' column), `"insufficient_rows"` (complete rows not exceeding the number of
#' predictors plus two), `"rank_deficient"` (intercept, both proxies, and
#' climate not of full rank), `"spatial_not_estimable"` (no dbMEM basis or
#' selection; not fitted), `"no_spatial_terms_selected"` (fitted with the
#' three focal groups only), and `"spatial_model_estimated"` (fitted with the
#' selected dbMEMs as the group `space`). The single-proxy runs count the
#' last two as estimable. The dbMEM selection uses
#' `select_dbmem_predictors()` with the intercept and all focal predictors as
#' conditions. Residual Moran diagnostics are not computed.
#' @examples
#' \dontrun{
#' fit_human_overlap_slice_model(
#'   data_group = data_region_age,
#'   response_vars = c("n0", "n1"),
#'   predictor_vars = list(
#'     demography = "spd__spd_buffer",
#'     land_use = "kk10__spd_buffer",
#'     climate = "temp_annual"
#'   )
#' )
#' }
fit_human_overlap_slice_model <- function(
  data_group,
  response_vars,
  predictor_vars,
  id_col = "dataset_id",
  long_col = "long",
  lat_col = "lat",
  permutations = 999L,
  alpha = 0.05,
  min_unique_locations = 20L,
  min_residual_df = 10L,
  seed = 1234L
) {
  vec_candidate_columns <-
    unique(c(
      id_col, long_col, lat_col, response_vars,
      unlist(predictor_vars, use.names = FALSE)
    ))

  assertthat::assert_that(
    is.data.frame(data_group),
    is.character(response_vars),
    length(response_vars) > 0L,
    is.list(predictor_vars),
    setequal(names(predictor_vars), c("demography", "land_use", "climate")),
    length(predictor_vars) == 3L,
    all(vec_candidate_columns %in% names(data_group)),
    msg = "Overlap slice model inputs do not satisfy the contract."
  )

  list_active <-
    predictor_vars[c("demography", "land_use", "climate")] |>
    purrr::map(
      .f = ~ {
        vec_group_predictors <- .x

        purrr::keep(
          .x = vec_group_predictors,
          .p = ~ {
            vec_values <-
              data_group[[.x]]

            vec_finite <-
              vec_values[is.finite(vec_values)]

            length(vec_finite) > 1L &&
              dplyr::n_distinct(vec_finite) > 1L
          }
        )
      }
    )

  if (
    any(purrr::map_int(list_active, length) == 0L)
  ) {
    res <-
      build_human_overlap_slice_result(
        status = "missing_predictor_group",
        n_samples = nrow(data_group)
      )

    return(res)
  }

  vec_focal <-
    unlist(list_active, use.names = FALSE)

  vec_required <-
    unique(c(id_col, long_col, lat_col, response_vars, vec_focal))

  data_complete <-
    data_group |>
    dplyr::filter(
      stats::complete.cases(
        dplyr::across(dplyr::all_of(vec_required))
      )
    ) |>
    dplyr::mutate(.spatial_record_id = dplyr::row_number())

  if (
    nrow(data_complete) <= length(vec_focal) + 2L
  ) {
    res <-
      build_human_overlap_slice_result(
        status = "insufficient_rows",
        n_samples = nrow(data_complete)
      )

    return(res)
  }

  data_located <-
    validate_spatial_coordinates(
      data_source = data_complete,
      id_col = ".spatial_record_id",
      long_col = long_col,
      lat_col = lat_col
    )

  mat_response <-
    data_located |>
    dplyr::select(dplyr::all_of(response_vars)) |>
    as.matrix()

  mat_conditions <-
    cbind(
      intercept = 1,
      data_located |>
        dplyr::select(dplyr::all_of(vec_focal)) |>
        as.matrix()
    )

  design_rank <-
    qr(mat_conditions)[["rank"]]

  if (
    design_rank < ncol(mat_conditions)
  ) {
    res <-
      build_human_overlap_slice_result(
        status = "rank_deficient",
        n_samples = nrow(data_located),
        design_rank = design_rank
      )

    return(res)
  }

  result_dbmem <-
    compute_dbmem_basis(
      data_source = data_located,
      id_col = ".spatial_record_id",
      long_col = long_col,
      lat_col = lat_col,
      min_unique_locations = min_unique_locations
    )

  vec_mem_names <-
    names(result_dbmem[["basis"]]) |>
    stringr::str_subset("^dbmem_")

  # The dbMEMs are selected conditional on all three focal groups, the rule
  #   of the single-proxy runs with both proxies as conditions.
  result_selection <-
    if (
      length(vec_mem_names) == 0L
    ) {
      build_empty_dbmem_selection(
        status_value = "spatial_not_estimable",
        n_complete = nrow(data_located),
        n_candidates = 0L
      )
    } else {
      select_dbmem_predictors(
        response = mat_response,
        mem_basis = result_dbmem[["basis"]][vec_mem_names],
        conditions = mat_conditions,
        permutations = permutations,
        alpha = alpha,
        min_residual_df = min_residual_df,
        seed = seed
      )
    }

  if (
    result_selection[["status"]] == "spatial_not_estimable"
  ) {
    res <-
      build_human_overlap_slice_result(
        status = "spatial_not_estimable",
        n_samples = nrow(data_located),
        design_rank = design_rank,
        selection_status = result_selection[["status"]]
      )

    return(res)
  }

  vec_selected <-
    as.character(result_selection[["selected_names"]])

  data_model <-
    data_located |>
    dplyr::bind_cols(result_dbmem[["basis"]][vec_mem_names])

  list_groups <-
    if (
      length(vec_selected) == 0L
    ) {
      list_active
    } else {
      c(list_active, list(space = vec_selected))
    }

  fit_overlap <-
    fit_human_overlap_hvarpart(
      data_source = data_model,
      response_vars = response_vars,
      predictor_vars = list_groups,
      time_series = FALSE
    )

  res <-
    build_human_overlap_slice_result(
      status = dplyr::if_else(
        length(vec_selected) == 0L,
        "no_spatial_terms_selected",
        "spatial_model_estimated"
      ),
      n_samples = nrow(data_located),
      design_rank = design_rank,
      selection_status = result_selection[["status"]],
      selected_dbmem = vec_selected,
      fit_overlap = fit_overlap
    )

  return(res)
}
