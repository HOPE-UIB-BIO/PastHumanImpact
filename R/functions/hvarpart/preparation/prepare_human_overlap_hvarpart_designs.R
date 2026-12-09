#' @title Prepare demography and land-use overlap HVarPart designs
#' @description
#' Combine each analytical unit with its shared climate selection and with
#' one demography and one land-use predictor, kept as separate groups, so
#' the overlap between the two human proxies can be partitioned.
#' @param data_units
#' Data frame with the unit identifier columns and a list column of unit
#' data.
#' @param data_climate_selection
#' Shared climate selection for the same units, with the unit columns and
#' `climate_status`, `climate_predictors` (list), `climate_set`,
#' `selection_error`, and `selection_audit` (list), as published by the
#' single-proxy inputs.
#' @param unit_columns
#' Character vector of columns identifying an analytical unit.
#' @param demography_column
#' Name of the demography proxy column in each unit's data.
#' @param land_use_column
#' Name of the land-use proxy column in each unit's data.
#' @param data_col
#' Name of the list column holding each unit's data frame.
#' @param drop_rows_without_human
#' Logical. If `TRUE`, rows missing either proxy are removed from a unit
#' before the proxies are checked (records without a proxy value in a
#' continental-group-by-age unit). If `FALSE` (default), rows are kept.
#' @param max_cor
#' Maximum absolute within-group correlation passed to
#' `select_local_hvarpart_predictor_group()`.
#' @param max_vif
#' Maximum within-group variance inflation factor passed to
#' `select_local_hvarpart_predictor_group()`.
#' @return
#' A tibble with one row per unit: the unit columns, `selection_status`,
#' `selection_error`, `n_rows_without_human`, `climate_set`, the data list
#' column (named by `data_col`), `predictor_vars` (list with `demography`,
#' `land_use`, and `climate`), and `selection_audit` (list).
#' @details
#' The climate block is copied unchanged from `data_climate_selection`. Each
#' proxy is checked on its own with
#' `select_local_hvarpart_predictor_group()`, so a constant or non-finite
#' proxy is not selected. The proxies are deliberately not filtered against
#' each other: their shared variation is the quantity of interest.
#' `selection_status` is `"human_selection_error"`,
#' `"climate_selection_error"`, `"missing_human_predictor"` (either proxy not
#' selected), `"missing_climate_predictor"`, or
#' `"eligible_for_design_check"`, in that order of precedence. The function
#' stops with an error when a unit has no climate selection or more than
#' one, or when a unit lacks a proxy column.
#' @examples
#' \dontrun{
#' prepare_human_overlap_hvarpart_designs(
#'   data_units = units,
#'   data_climate_selection = climate,
#'   unit_columns = "dataset_id",
#'   demography_column = "spd__spd_buffer",
#'   land_use_column = "kk10__spd_buffer"
#' )
#' }
prepare_human_overlap_hvarpart_designs <- function(
  data_units,
  data_climate_selection,
  unit_columns,
  demography_column,
  land_use_column,
  data_col = "data_merge",
  drop_rows_without_human = FALSE,
  max_cor = 0.8,
  max_vif = 5
) {
  assertthat::assert_that(
    is.data.frame(data_units),
    is.character(unit_columns),
    length(unit_columns) > 0L,
    assertthat::is.string(data_col),
    all(c(unit_columns, data_col) %in% names(data_units)),
    is.list(data_units[[data_col]]),
    !anyDuplicated(data_units[unit_columns]),
    is.data.frame(data_climate_selection),
    all(c(unit_columns, "climate_status", "climate_predictors",
      "climate_set", "selection_error", "selection_audit") %in%
      names(data_climate_selection)),
    assertthat::is.string(demography_column),
    assertthat::is.string(land_use_column),
    demography_column != land_use_column,
    assertthat::is.flag(drop_rows_without_human),
    !is.na(drop_rows_without_human),
    msg = "Overlap design inputs do not satisfy the contract."
  )

  data_joined <-
    data_units |>
    dplyr::select(dplyr::all_of(c(unit_columns, data_col))) |>
    dplyr::left_join(
      data_climate_selection |>
        dplyr::select(
          dplyr::all_of(c(
            unit_columns, "climate_status", "climate_predictors",
            "climate_set", "selection_error", "selection_audit"
          ))
        ) |>
        dplyr::rename(
          climate_error = "selection_error",
          climate_audit = "selection_audit"
        ) |>
        dplyr::mutate(.has_climate = TRUE),
      by = dplyr::join_by(!!!rlang::syms(unit_columns)),
      relationship = "one-to-one"
    )

  if (
    !all(data_joined[[".has_climate"]] %in% TRUE)
  ) {
    cli::cli_abort(
      "Every analytical unit needs exactly one climate selection."
    )
  }

  res <-
    seq_len(nrow(data_joined)) |>
    purrr::map(
      .f = ~ {
        index_unit <- .x

        data_unit_row <-
          data_joined[index_unit, ]

        data_unit <-
          data_unit_row[[data_col]][[1]]

        if (
          !all(c(demography_column, land_use_column) %in% names(data_unit))
        ) {
          cli::cli_abort(
            "Unit {index_unit} lacks a demography or land-use proxy column."
          )
        }

        vec_without_human <-
          is.na(data_unit[[demography_column]]) |
            is.na(data_unit[[land_use_column]])

        data_unit_model <-
          if (
            isTRUE(drop_rows_without_human)
          ) {
            data_unit[!vec_without_human, , drop = FALSE]
          } else {
            data_unit
          }

        n_without_human <-
          if (
            isTRUE(drop_rows_without_human)
          ) {
            sum(vec_without_human)
          } else {
            0L
          }

        # Each proxy is checked on its own; they are not filtered against
        #   each other because their shared variation is the target.
        demography <-
          select_local_hvarpart_predictor_group(
            data_source = data_unit_model,
            candidates = demography_column,
            group_name = "demography",
            max_cor = max_cor,
            max_vif = max_vif
          )

        land_use <-
          select_local_hvarpart_predictor_group(
            data_source = data_unit_model,
            candidates = land_use_column,
            group_name = "land_use",
            max_cor = max_cor,
            max_vif = max_vif
          )

        vec_climate <-
          data_unit_row[["climate_predictors"]][[1]]

        selection_status <-
          dplyr::case_when(
            demography[["status"]] == "selection_error" ||
              land_use[["status"]] == "selection_error" ~
              "human_selection_error",
            data_unit_row[["climate_status"]] == "selection_error" ~
              "climate_selection_error",
            length(demography[["selected"]]) == 0L ||
              length(land_use[["selected"]]) == 0L ~
              "missing_human_predictor",
            length(vec_climate) == 0L ~ "missing_climate_predictor",
            .default = "eligible_for_design_check"
          )

        vec_errors <-
          c(
            demography[["error_message"]],
            land_use[["error_message"]],
            data_unit_row[["climate_error"]]
          ) |>
          stats::na.omit()

        selection_error <-
          if (
            length(vec_errors) == 0L
          ) {
            NA_character_
          } else {
            stringr::str_c(vec_errors, collapse = "; ")
          }

        data_design <-
          tibble::tibble(
            selection_status = selection_status,
            selection_error = selection_error,
            n_rows_without_human = as.integer(n_without_human),
            climate_set = data_unit_row[["climate_set"]],
            data_merge = list(data_unit_model),
            predictor_vars = list(
              list(
                demography = demography[["selected"]],
                land_use = land_use[["selected"]],
                climate = vec_climate
              )
            ),
            selection_audit = list(
              dplyr::bind_rows(
                data_unit_row[["climate_audit"]][[1]],
                demography[["audit"]],
                land_use[["audit"]]
              )
            )
          ) |>
          dplyr::rename(!!data_col := "data_merge")

        dplyr::bind_cols(
          data_unit_row |>
            dplyr::select(dplyr::all_of(unit_columns)),
          data_design
        )
      }
    ) |>
    dplyr::bind_rows()

  return(res)
}
