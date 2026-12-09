#' @title Add human-proxy columns to nested single-proxy H1 units
#' @description
#' Join extra human-proxy columns (for example other spatial supports) into
#' the nested data of record units or region-by-age units, leaving every
#' existing column and row unchanged.
#' @param data_units
#' Units with a list column `data_merge`: record units (one row per record,
#' outer column `dataset_id`, nested rows keyed by `age`) or region-by-age
#' units (outer column `age`, nested rows keyed by `dataset_id`).
#' @param data_proxy_columns
#' Wide proxy columns from `prepare_human_proxy_predictor_columns()`, with
#' columns `dataset_id`, `age`, and one column per proxy and support.
#' @param outer_column
#' `"dataset_id"` for record units or `"age"` for region-by-age units.
#' @return
#' `data_units` with the proxy columns of `data_proxy_columns` appended to
#' every nested data frame; rows without a matching value receive `NA`.
#' @details
#' The function stops with an error when a proxy column already exists in a
#' nested data frame, so a support cannot be silently replaced, or when the
#' join would duplicate nested rows.
#' @examples
#' \dontrun{
#' prepare_human_proxy_unit_columns(
#'   data_units = data_record_units,
#'   data_proxy_columns = data_proxy_columns,
#'   outer_column = "dataset_id"
#' )
#' }
prepare_human_proxy_unit_columns <- function(
  data_units,
  data_proxy_columns,
  outer_column = c("dataset_id", "age")
) {
  outer_column <-
    match.arg(outer_column)

  assertthat::assert_that(
    is.data.frame(data_units),
    all(c(outer_column, "data_merge") %in% names(data_units)),
    is.list(data_units[["data_merge"]]),
    is.data.frame(data_proxy_columns),
    all(c("dataset_id", "age") %in% names(data_proxy_columns)),
    ncol(data_proxy_columns) > 2L,
    !anyDuplicated(data_proxy_columns[c("dataset_id", "age")]),
    msg = "Human-proxy unit-column inputs do not satisfy the contract."
  )

  inner_column <-
    dplyr::if_else(outer_column == "dataset_id", "age", "dataset_id")

  vec_proxy_columns <-
    setdiff(names(data_proxy_columns), c("dataset_id", "age"))

  vec_existing <-
    data_units[["data_merge"]] |>
    purrr::map(names) |>
    unlist(use.names = FALSE) |>
    unique()

  if (
    any(vec_proxy_columns %in% vec_existing)
  ) {
    cli::cli_abort(
      c(
        "Proxy columns already exist in the unit data.",
        "x" = "Columns: {.val {intersect(vec_proxy_columns, vec_existing)}}."
      )
    )
  }

  data_lookup <-
    data_proxy_columns |>
    dplyr::mutate(
      dataset_id = as.character(.data[["dataset_id"]]),
      age = as.numeric(.data[["age"]])
    ) |>
    tidyr::nest(proxy_values = -dplyr::all_of(outer_column))

  data_empty <-
    data_lookup[["proxy_values"]][[1]] |>
    dplyr::slice(0)

  res <-
    data_units |>
    dplyr::mutate(
      data_merge = purrr::map2(
        .x = .data[["data_merge"]],
        .y = .data[[outer_column]],
        .f = ~ {
          vec_match <-
            which(data_lookup[[outer_column]] == .y)

          data_values <-
            if (
              length(vec_match) == 0L
            ) {
              data_empty
            } else {
              data_lookup[["proxy_values"]][[vec_match[1]]]
            }

          data_inner <-
            .x |>
            dplyr::mutate(
              .join_key = if (
                inner_column == "age"
              ) {
                as.numeric(.data[["age"]])
              } else {
                as.character(.data[["dataset_id"]])
              }
            )

          data_joined <-
            data_inner |>
            dplyr::left_join(
              data_values |>
                dplyr::rename(.join_key = dplyr::all_of(inner_column)),
              by = dplyr::join_by(".join_key"),
              relationship = "many-to-one"
            ) |>
            dplyr::select(-dplyr::all_of(".join_key"))

          data_joined
        }
      )
    )

  return(res)
}
