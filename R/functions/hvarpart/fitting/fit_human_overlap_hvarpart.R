#' @title Fit an HVarPart model with separate human predictor groups
#' @description
#' Fit one hierarchical variation partitioning model with two or more named
#' predictor groups and return its commonality fractions together with an
#' independently computed adjusted R-squared of the full model.
#' @param data_source
#' Data frame with the response and predictor columns and no missing
#' values in them.
#' @param response_vars
#' Character vector of response columns.
#' @param predictor_vars
#' Named list of at least two predictor groups, each a non-empty character
#' vector of columns. No column may belong to two groups.
#' @param time_series
#' Logical passed to `fit_varhp()`.
#' @return
#' A list with `overlap_hvarpart` (the `fit_varhp()` result, whose
#' `varhp_output$Var.part` holds the commonality fractions),
#' `total_adjusted_r_squared` (adjusted R-squared of a scaled RDA of the
#' responses on all predictors, computed with
#' `compute_partial_rda_adjusted_r_squared()`), and `predictor_groups` (the
#' group names).
#' @details
#' `fit_varhp()` silently drops a predictor group whose columns are all
#' constant or zero. The function stops with an error when the commonality
#' table does not have `2^k - 1` fractions plus the total for the `k`
#' groups supplied, so a dropped group never passes unnoticed. Callers should
#' supply only non-constant predictors. Significance is not tested.
#' @examples
#' \dontrun{
#' fit_human_overlap_hvarpart(
#'   data_source = data_record,
#'   response_vars = c("n0", "n1"),
#'   predictor_vars = list(
#'     demography = "spd__spd_buffer",
#'     land_use = "kk10__spd_buffer",
#'     climate = c("temp_annual", "prec_summer"),
#'     time = "time"
#'   )
#' )
#' }
fit_human_overlap_hvarpart <- function(
  data_source,
  response_vars,
  predictor_vars,
  time_series = FALSE
) {
  vec_predictors <-
    unlist(predictor_vars, use.names = FALSE)

  assertthat::assert_that(
    is.data.frame(data_source),
    is.character(response_vars),
    length(response_vars) > 0L,
    is.list(predictor_vars),
    length(predictor_vars) >= 2L,
    !is.null(names(predictor_vars)),
    all(nzchar(names(predictor_vars))),
    !anyDuplicated(names(predictor_vars)),
    all(purrr::map_lgl(predictor_vars, ~ is.character(.x) && length(.x) > 0)),
    !anyDuplicated(vec_predictors),
    all(c(response_vars, vec_predictors) %in% names(data_source)),
    assertthat::is.flag(time_series),
    !is.na(time_series),
    msg = "Overlap HVarPart inputs do not satisfy the contract."
  )

  data_model <-
    data_source |>
    dplyr::select(dplyr::all_of(c(response_vars, vec_predictors)))

  if (
    any(!stats::complete.cases(data_model))
  ) {
    cli::cli_abort("Overlap HVarPart data contain missing values.")
  }

  result_hvarpart <-
    fit_varhp(
      data_source = data_model,
      response_vars = response_vars,
      predictor_vars = predictor_vars,
      run_all_predictors = FALSE,
      time_series = time_series,
      get_significance = FALSE
    )

  mat_var_part <-
    result_hvarpart[["varhp_output"]][["Var.part"]]

  n_expected_rows <-
    2L^length(predictor_vars)

  # fit_varhp() drops constant or all-zero groups without a message; a
  #   fraction table of the wrong size means a group was lost.
  if (
    is.null(mat_var_part) || nrow(mat_var_part) != n_expected_rows
  ) {
    cli::cli_abort(
      c(
        "A predictor group was dropped from the overlap model.",
        "i" = "Supply only non-constant predictors in every group."
      )
    )
  }

  mat_response <-
    data_model |>
    dplyr::select(dplyr::all_of(response_vars)) |>
    as.matrix()

  mat_predictors <-
    data_model |>
    dplyr::select(dplyr::all_of(vec_predictors)) |>
    as.matrix()

  total_adjusted_r_squared <-
    compute_partial_rda_adjusted_r_squared(
      response = mat_response,
      explanatory = mat_predictors
    )

  res <-
    list(
      overlap_hvarpart = result_hvarpart,
      total_adjusted_r_squared = total_adjusted_r_squared,
      predictor_groups = names(predictor_vars)
    )

  return(res)
}
