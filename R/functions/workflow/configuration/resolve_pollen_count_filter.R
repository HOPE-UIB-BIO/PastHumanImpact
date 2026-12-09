#' @title Resolve one pollen-count filter setting
#' @description
#' Select the single row of the pollen-count filter registry whose key column
#' equals a value, and return it as a named list for use in pipeline
#' commands.
#' @param data_filters
#' Registry returned by `load_pollen_count_filters()`.
#' @param key_column
#' Character scalar column used for the lookup, for example
#' `"pollen_count_filter_id"` or `"h1_configuration_reference"`.
#' @param key_value
#' Character scalar value to look up.
#' @return
#' A named list with one element per registry column, each of length one.
#' @details
#' The function stops with an error when no row or more than one row
#' matches, so a pipeline never runs with an unregistered or ambiguous
#' setting.
#' @examples
#' \dontrun{
#' resolve_pollen_count_filter(
#'   data_filters = data_filters,
#'   key_column = "pollen_count_filter_id",
#'   key_value = "target_300_min_150"
#' )
#' }
resolve_pollen_count_filter <- function(
  data_filters,
  key_column,
  key_value
) {
  assertthat::assert_that(
    is.data.frame(data_filters),
    assertthat::is.string(key_column),
    key_column %in% names(data_filters),
    assertthat::is.string(key_value),
    !is.na(key_value),
    msg = "Pollen-count filter lookup inputs do not satisfy the contract."
  )

  data_matching <-
    data_filters |>
    dplyr::filter(
      as.character(.data[[key_column]]) == key_value
    )

  n_matching <-
    nrow(data_matching)

  if (
    n_matching == 0L
  ) {
    cli::cli_abort(
      c(
        "No pollen-count filter has {.field {key_column}} {.val {key_value}}.",
        "i" = "Register the setting in the pollen-count filter registry."
      )
    )
  }

  if (
    n_matching > 1L
  ) {
    cli::cli_abort(
      c(
        "Lookup {.val {key_value}} matches more than one pollen-count filter.",
        "x" = stringr::str_c(
          "{n_matching} rows share {.field {key_column}} ",
          "{.val {key_value}}."
        )
      )
    )
  }

  res <-
    data_matching |>
    as.list() |>
    purrr::map(.f = ~ .x[[1L]])

  return(res)
}
