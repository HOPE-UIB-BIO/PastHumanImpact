#' @title Fit demography and land-use overlap models for many units
#' @description
#' Apply a single-unit overlap fitter to every eligible design, keep units
#' that are not eligible with their selection status, and record caught
#' errors, so every unit has an explicit status.
#' @param data_designs
#' Output of `prepare_human_overlap_hvarpart_designs()`.
#' @param response_vars
#' Character vector of response columns.
#' @param unit_columns
#' Character vector of columns identifying a unit.
#' @param model_fitter
#' Single-unit fitter, such as `fit_human_overlap_record_model()` or
#' `fit_human_overlap_slice_model()`. It receives the unit data as its first
#' argument and `response_vars` and `predictor_vars` by name.
#' @param seed
#' Base integer random seed; unit `i` receives `seed + i` when the fitter
#' has a `seed` argument.
#' @param data_col
#' Name of the list column holding each unit's data frame.
#' @param ...
#' Further arguments passed to `model_fitter`.
#' @return
#' The designs without the data and audit list columns, plus `status`,
#' `n_samples`, `n_unique_ages`, `design_rank`, `residual_df`,
#' `n_selected_dbmem`, `total_adjusted_r_squared`, `error_message`, and
#' `result` (the fitter's list, with `overlap_hvarpart` when estimated).
#' @details
#' A design whose `selection_status` is not `"eligible_for_design_check"` is
#' not fitted; its `status` is its selection status. A fitter error is
#' caught and gives `status = "model_error"` with the message in
#' `error_message`. Values that a fitter does not return are `NA`.
#' @examples
#' \dontrun{
#' fit_human_overlap_models(
#'   data_designs = designs,
#'   response_vars = c("n0", "n1"),
#'   unit_columns = "dataset_id",
#'   model_fitter = fit_human_overlap_record_model
#' )
#' }
fit_human_overlap_models <- function(
  data_designs,
  response_vars,
  unit_columns,
  model_fitter,
  seed = 1234L,
  data_col = "data_merge",
  ...
) {
  assertthat::assert_that(
    is.data.frame(data_designs),
    is.character(unit_columns),
    length(unit_columns) > 0L,
    assertthat::is.string(data_col),
    all(c(unit_columns, "selection_status", data_col, "predictor_vars") %in%
      names(data_designs)),
    is.character(response_vars),
    length(response_vars) > 0L,
    is.function(model_fitter),
    is.numeric(seed),
    length(seed) == 1L,
    msg = "Overlap model designs do not satisfy the contract."
  )

  flag_fitter_seed <-
    "seed" %in% names(formals(model_fitter))

  list_extra <-
    rlang::list2(...)

  fitter_safe <-
    purrr::safely(model_fitter)

  list_fits <-
    seq_len(nrow(data_designs)) |>
    purrr::map(
      .f = ~ {
        index_row <- .x

        data_unit <-
          data_designs[[data_col]][[index_row]]

        selection_status <-
          data_designs[["selection_status"]][[index_row]]

        if (
          selection_status != "eligible_for_design_check"
        ) {
          res_skipped <-
            list(
              result = list(
                status = selection_status,
                n_samples = nrow(data_unit)
              ),
              error_message = NA_character_
            )

          return(res_skipped)
        }

        list_seed <-
          if (
            isTRUE(flag_fitter_seed)
          ) {
            list(seed = as.integer(seed + index_row))
          } else {
            list()
          }

        fitted <-
          rlang::exec(
            fitter_safe,
            data_unit,
            response_vars = response_vars,
            predictor_vars = data_designs[["predictor_vars"]][[index_row]],
            !!!list_seed,
            !!!list_extra
          )

        if (
          !is.null(fitted[["error"]])
        ) {
          res_failed <-
            list(
              result = list(
                status = "model_error",
                n_samples = nrow(data_unit)
              ),
              error_message = conditionMessage(fitted[["error"]])
            )

          return(res_failed)
        }

        list(
          result = fitted[["result"]],
          error_message = NA_character_
        )
      }
    )

  list_results <-
    purrr::map(list_fits, "result")

  res <-
    data_designs |>
    dplyr::select(
      -dplyr::any_of(c(data_col, "selection_audit"))
    ) |>
    dplyr::mutate(
      status = purrr::map_chr(
        list_results,
        ~ purrr::pluck(.x, "status", .default = NA_character_)
      ),
      n_samples = purrr::map_int(
        list_results,
        ~ as.integer(purrr::pluck(.x, "n_samples", .default = NA_integer_))
      ),
      n_unique_ages = purrr::map_int(
        list_results,
        ~ as.integer(
          purrr::pluck(.x, "n_unique_ages", .default = NA_integer_)
        )
      ),
      design_rank = purrr::map_int(
        list_results,
        ~ as.integer(purrr::pluck(.x, "design_rank", .default = NA_integer_))
      ),
      residual_df = purrr::map_int(
        list_results,
        ~ as.integer(purrr::pluck(.x, "residual_df", .default = NA_integer_))
      ),
      n_selected_dbmem = purrr::map_int(
        list_results,
        ~ as.integer(
          purrr::pluck(.x, "n_selected_dbmem", .default = NA_integer_)
        )
      ),
      total_adjusted_r_squared = purrr::map_dbl(
        list_results,
        ~ as.numeric(
          purrr::pluck(.x, "total_adjusted_r_squared", .default = NA_real_)
        )
      ),
      error_message = purrr::map_chr(list_fits, "error_message"),
      result = list_results
    )

  return(res)
}
