#' @title Prepare the unit values of temporal H1 for the summaries
#' @description
#' Stack the overlap categories of every continental-group-by-age overlap
#' run and flag the units shared by the three main proxies.
#' @param data_specifications
#' Output of `build_human_overlap_specifications()` with columns `model_id`
#' and `analytical_unit`.
#' @param list_overlap_results
#' Named list of the public tables of each overlap run, named by overlap
#' profile ID; `table_h1_overlap_categories` (with `region` and `age`) is
#' used.
#' @param data_shared_units
#' Units shared by the three main proxies with columns `analysis`, `region`
#' (the continental group), and `age`; rows with
#' `analysis == "temporal_h1"` are used.
#' @return
#' The stacked `table_h1_overlap_categories` with the logical column
#' `is_main_shared_unit`.
#' @examples
#' \dontrun{
#' prepare_human_overlap_unit_values(
#'   data_specifications = specifications,
#'   list_overlap_results = overlap_results,
#'   data_shared_units = shared_units
#' )
#' }
prepare_human_overlap_unit_values <- function(
  data_specifications,
  list_overlap_results,
  data_shared_units
) {
  assertthat::assert_that(
    is.data.frame(data_specifications),
    all(c("model_id", "analytical_unit") %in% names(data_specifications)),
    is.list(list_overlap_results),
    is.data.frame(data_shared_units),
    all(c("analysis", "region", "age") %in% names(data_shared_units)),
    msg = "Overlap unit-value inputs do not satisfy the contract."
  )

  vec_slice_profiles <-
    data_specifications |>
    dplyr::filter(.data[["analytical_unit"]] == "time_slice") |>
    dplyr::pull("model_id")

  assertthat::assert_that(
    all(vec_slice_profiles %in% names(list_overlap_results)),
    msg = "Overlap unit-value inputs do not satisfy the contract."
  )

  data_shared <-
    data_shared_units |>
    dplyr::filter(.data[["analysis"]] == "temporal_h1") |>
    dplyr::distinct(.data[["region"]], .data[["age"]]) |>
    dplyr::mutate(is_main_shared_unit = TRUE)

  res <-
    list_overlap_results[vec_slice_profiles] |>
    purrr::map("table_h1_overlap_categories") |>
    dplyr::bind_rows() |>
    dplyr::left_join(
      data_shared,
      by = dplyr::join_by("region", "age"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      is_main_shared_unit = dplyr::coalesce(
        .data[["is_main_shared_unit"]],
        FALSE
      )
    )

  return(res)
}
