#' @title Compute the correlation of two human proxies within each unit
#' @description
#' Compute the Pearson correlation between a demography proxy and a
#' land-use proxy within each analytical unit (over the ages of a record or
#' over the records of a continental-group-by-age unit).
#' @param data_units
#' Data frame with the unit identifier columns and a list column of unit
#' data.
#' @param unit_columns
#' Character vector of columns identifying a unit.
#' @param demography_column
#' Name of the demography proxy column.
#' @param land_use_column
#' Name of the land-use proxy column.
#' @param data_col
#' Name of the list column holding each unit's data frame.
#' @return
#' A tibble with the `unit_columns`, `n_pairs` (rows with both proxies
#' finite), and `correlation`.
#' @details
#' `correlation` is `NA` when fewer than three complete pairs remain or
#' either proxy is constant over them. The function stops with an error when
#' a unit lacks a proxy column.
#' @examples
#' \dontrun{
#' compute_human_proxy_within_unit_correlation(
#'   data_units = units,
#'   unit_columns = "dataset_id",
#'   demography_column = "spd__spd_buffer",
#'   land_use_column = "kk10__spd_buffer"
#' )
#' }
compute_human_proxy_within_unit_correlation <- function(
  data_units,
  unit_columns,
  demography_column,
  land_use_column,
  data_col = "data_merge"
) {
  assertthat::assert_that(
    is.data.frame(data_units),
    is.character(unit_columns),
    length(unit_columns) > 0L,
    assertthat::is.string(data_col),
    all(c(unit_columns, data_col) %in% names(data_units)),
    is.list(data_units[[data_col]]),
    assertthat::is.string(demography_column),
    assertthat::is.string(land_use_column),
    msg = "Within-unit correlation inputs do not satisfy the contract."
  )

  list_values <-
    data_units[[data_col]] |>
    purrr::imap(
      .f = ~ {
        data_unit <- .x

        if (
          !all(c(demography_column, land_use_column) %in% names(data_unit))
        ) {
          cli::cli_abort(
            "Unit {.y} lacks a demography or land-use proxy column."
          )
        }

        vec_demography <-
          data_unit[[demography_column]]

        vec_land_use <-
          data_unit[[land_use_column]]

        flag_pair <-
          is.finite(vec_demography) & is.finite(vec_land_use)

        n_pairs <-
          sum(flag_pair)

        flag_estimable <-
          n_pairs >= 3L &&
            dplyr::n_distinct(vec_demography[flag_pair]) > 1L &&
            dplyr::n_distinct(vec_land_use[flag_pair]) > 1L

        value_correlation <-
          if (
            isTRUE(flag_estimable)
          ) {
            stats::cor(
              x = vec_demography[flag_pair],
              y = vec_land_use[flag_pair]
            )
          } else {
            NA_real_
          }

        tibble::tibble(
          n_pairs = as.integer(n_pairs),
          correlation = value_correlation
        )
      }
    )

  data_values <-
    dplyr::bind_rows(
      tibble::tibble(
        n_pairs = integer(),
        correlation = numeric()
      ),
      list_values
    )

  res <-
    dplyr::bind_cols(
      data_units |>
        dplyr::select(dplyr::all_of(unit_columns)),
      data_values
    )

  return(res)
}
