#' @title Stack the record sets of the temporal H1 unit values
#' @description
#' Build the two record sets summarised for temporal H1: all estimable
#' continental-group-by-age units, and the units shared by the three main
#' proxies.
#' @param data_unit_values
#' Output of `prepare_human_overlap_unit_values()` with the logical column
#' `is_main_shared_unit`.
#' @return
#' A tibble with `record_set` (`"all_estimable"` or `"main_shared"`) followed
#' by the columns of `data_unit_values`; the rows of all units come first,
#' then the shared units.
#' @examples
#' \dontrun{
#' prepare_human_overlap_unit_record_sets(
#'   data_unit_values = unit_values
#' )
#' }
prepare_human_overlap_unit_record_sets <- function(data_unit_values) {
  assertthat::assert_that(
    is.data.frame(data_unit_values),
    "is_main_shared_unit" %in% names(data_unit_values),
    msg = "Overlap unit record-set inputs do not satisfy the contract."
  )

  assertthat::assert_that(
    is.logical(data_unit_values[["is_main_shared_unit"]]),
    msg = "Overlap unit record-set inputs do not satisfy the contract."
  )

  res <-
    dplyr::bind_rows(
      all_estimable = data_unit_values,
      main_shared = dplyr::filter(
        data_unit_values,
        .data[["is_main_shared_unit"]]
      ),
      .id = "record_set"
    )

  return(res)
}
