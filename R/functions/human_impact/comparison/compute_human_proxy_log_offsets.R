#' @title Compute log offsets for human-proxy columns
#' @description
#' Compute, for each human-proxy column, the constant added before a log
#' transformation: a fraction of the smallest positive value of the column
#' over every unit.
#' @param data_units
#' Data frame with a list column of unit data frames.
#' @param human_columns
#' Character vector of proxy columns present in every unit data frame.
#' @param data_col
#' Name of the list column. Default `"data_merge"`.
#' @param offset_fraction
#' Positive numeric scalar multiplied with the smallest positive value.
#' Default 0.5 (half the smallest positive value).
#' @return
#' Tibble with one row per column in the order of `human_columns`:
#' `column` (character), `min_positive` (numeric), `offset_fraction`
#' (numeric), and `offset` (numeric, `offset_fraction * min_positive`).
#' @details
#' Missing values are ignored. A negative value or a column without any
#' positive value is an error, because the offset would not make every
#' value positive.
#' @examples
#' \dontrun{
#' compute_human_proxy_log_offsets(units, c("kk10__spd_buffer"))
#' }
compute_human_proxy_log_offsets <- function(
  data_units,
  human_columns,
  data_col = "data_merge",
  offset_fraction = 0.5
) {
  assertthat::assert_that(
    is.data.frame(data_units),
    assertthat::is.string(data_col),
    data_col %in% names(data_units),
    is.list(data_units[[data_col]]),
    is.character(human_columns),
    length(human_columns) > 0L,
    all(
      purrr::map_lgl(
        data_units[[data_col]],
        .f = ~ all(human_columns %in% names(.x))
      )
    ),
    is.numeric(offset_fraction),
    length(offset_fraction) == 1L,
    !is.na(offset_fraction),
    offset_fraction > 0,
    msg = "Log-offset inputs do not satisfy the contract."
  )

  res <-
    human_columns |>
    purrr::map(
      .f = ~ {
        column_name <- .x

        vec_values <-
          data_units[[data_col]] |>
          purrr::map(.f = ~ as.numeric(.x[[column_name]])) |>
          unlist(use.names = FALSE)

        vec_values_present <-
          vec_values[!is.na(vec_values)]

        if (
          any(vec_values_present < 0)
        ) {
          cli::cli_abort(
            "Column {.val {column_name}} has negative values."
          )
        }

        if (
          !any(vec_values_present > 0)
        ) {
          cli::cli_abort(
            "Column {.val {column_name}} has no positive value."
          )
        }

        min_positive <-
          min(vec_values_present[vec_values_present > 0])

        tibble::tibble(
          column = column_name,
          min_positive = min_positive,
          offset_fraction = offset_fraction,
          offset = offset_fraction * min_positive
        )
      }
    ) |>
    dplyr::bind_rows()

  return(res)
}
