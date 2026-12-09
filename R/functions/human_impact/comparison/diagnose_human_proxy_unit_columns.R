#' @title Compare nested human-proxy columns with rebuilt columns
#' @description
#' Check that human-proxy columns rebuilt from the data layer reproduce the
#' columns already stored in the nested data of single-proxy H1 units, so
#' that extra supports joined later use the same record, age, and value
#' contract.
#' @param data_units
#' Units with a list column `data_merge`: record units (outer column
#' `dataset_id`, nested rows keyed by `age`) or region-by-age units (outer
#' column `age`, nested rows keyed by `dataset_id`).
#' @param data_proxy_columns
#' Wide rebuilt proxy columns with columns `dataset_id`, `age`, and the
#' rebuilt columns named in `column_pairs`.
#' @param column_pairs
#' Named character vector: names are existing nested columns, values are the
#' rebuilt columns compared with them.
#' @param outer_column
#' `"dataset_id"` for record units or `"age"` for region-by-age units.
#' @return
#' A tibble with one row per column pair: `existing_column`,
#' `rebuilt_column`, `n_rows` (nested rows), `n_compared` (rows where both
#' values are present), `n_missing_mismatch` (rows where exactly one value
#' is missing), and `max_abs_difference` (`0` when nothing is compared).
#' @details
#' Rebuilt values are matched by record and age; nested rows without a
#' rebuilt row count as missing rebuilt values.
#' @examples
#' \dontrun{
#' diagnose_human_proxy_unit_columns(
#'   data_record_units, data_columns, c(kk10__radius_50km = "check_kk10"),
#'   "dataset_id"
#' )
#' }
diagnose_human_proxy_unit_columns <- function(
  data_units,
  data_proxy_columns,
  column_pairs,
  outer_column = c("dataset_id", "age")
) {
  outer_column <-
    match.arg(outer_column)

  inner_column <-
    dplyr::if_else(outer_column == "dataset_id", "age", "dataset_id")

  assertthat::assert_that(
    is.data.frame(data_units),
    all(c(outer_column, "data_merge") %in% names(data_units)),
    is.list(data_units[["data_merge"]]),
    is.data.frame(data_proxy_columns),
    all(c("dataset_id", "age") %in% names(data_proxy_columns)),
    is.character(column_pairs),
    length(column_pairs) > 0L,
    !is.null(names(column_pairs)),
    all(column_pairs %in% names(data_proxy_columns)),
    msg = "Human-proxy column diagnostic inputs do not satisfy the contract."
  )

  vec_existing_names <-
    data_units[["data_merge"]] |>
    purrr::map(names) |>
    unlist(use.names = FALSE) |>
    unique()

  assertthat::assert_that(
    all(names(column_pairs) %in% vec_existing_names),
    msg = "Human-proxy column diagnostic inputs do not satisfy the contract."
  )

  data_existing <-
    data_units |>
    dplyr::select(dplyr::all_of(c(outer_column, "data_merge"))) |>
    dplyr::mutate(
      data_merge = purrr::map(
        .x = .data[["data_merge"]],
        .f = ~ .x |>
          dplyr::select(
            dplyr::all_of(c(inner_column, names(column_pairs)))
          )
      )
    ) |>
    tidyr::unnest(cols = "data_merge") |>
    dplyr::mutate(
      dataset_id = as.character(.data[["dataset_id"]]),
      age = as.numeric(.data[["age"]])
    )

  data_joined <-
    data_existing |>
    dplyr::left_join(
      data_proxy_columns |>
        dplyr::mutate(
          dataset_id = as.character(.data[["dataset_id"]]),
          age = as.numeric(.data[["age"]])
        ) |>
        dplyr::select(
          dplyr::all_of(c("dataset_id", "age", unname(column_pairs)))
        ),
      by = dplyr::join_by("dataset_id", "age"),
      relationship = "many-to-one"
    )

  res <-
    column_pairs |>
    purrr::imap(
      .f = ~ {
        vec_existing <-
          data_joined[[.y]]

        vec_rebuilt <-
          data_joined[[.x]]

        vec_both <-
          !is.na(vec_existing) & !is.na(vec_rebuilt)

        tibble::tibble(
          existing_column = .y,
          rebuilt_column = unname(.x),
          n_rows = length(vec_existing),
          n_compared = sum(vec_both),
          n_missing_mismatch = sum(is.na(vec_existing) != is.na(vec_rebuilt)),
          max_abs_difference = if (
            any(vec_both)
          ) {
            max(abs(vec_existing[vec_both] - vec_rebuilt[vec_both]))
          } else {
            0
          }
        )
      }
    ) |>
    dplyr::bind_rows()

  return(res)
}
