#' @title Summarise zeros and distinct values in temporal-model records
#' @description
#' Count, for the records of one temporal model, how many are zero at every
#' age, the share of zero values, and the number of distinct values in the
#' common and the native window.
#' @param data_observed
#' Data frame of the observed records of one model, with an `age` column, the
#' response column `y_var`, and the record column `group_var`.
#' @param y_var Character scalar, the response column.
#' @param group_var Character scalar, the record (dataset) column.
#' @param common_window Numeric vector of two ages, the common window.
#' @param native_window Numeric vector of two ages, the native window.
#' @return
#' A one-row tibble with integer `n_records`, `n_all_zero_records`,
#' `n_distinct_common`, and `n_distinct_native`, and numeric
#' `share_zero_values`.
#' @examples
#' \dontrun{
#' summarise_temporal_model_record_zeros(
#'   data_observed = data_observed,
#'   y_var = "value",
#'   group_var = "dataset_id",
#'   common_window = c(2000, 8000),
#'   native_window = c(500, 8500)
#' )
#' }
summarise_temporal_model_record_zeros <- function(
  data_observed,
  y_var,
  group_var,
  common_window,
  native_window
) {
  assertthat::assert_that(
    assertthat::is.string(y_var),
    assertthat::is.string(group_var),
    msg = "`y_var` and `group_var` must be character scalars."
  )

  assertthat::assert_that(
    is.data.frame(data_observed),
    all(c("age", y_var, group_var) %in% names(data_observed)),
    msg = "`data_observed` must contain `age`, `y_var`, and `group_var`."
  )

  assertthat::assert_that(
    is.numeric(common_window),
    length(common_window) == 2L,
    is.numeric(native_window),
    length(native_window) == 2L,
    msg = "`common_window` and `native_window` must be two ages each."
  )

  vec_values <-
    dplyr::pull(data_observed, dplyr::all_of(y_var))

  vec_ages <-
    dplyr::pull(data_observed, "age")

  data_records <-
    data_observed |>
    dplyr::summarise(
      is_all_zero = all(.data[[y_var]] == 0),
      .by = dplyr::all_of(group_var)
    )

  is_common <-
    vec_ages >= common_window[1] & vec_ages <= common_window[2]

  is_native <-
    vec_ages >= native_window[1] & vec_ages <= native_window[2]

  res <-
    tibble::tibble(
      n_records = nrow(data_records),
      n_all_zero_records = sum(data_records[["is_all_zero"]]),
      share_zero_values = mean(vec_values == 0),
      n_distinct_common = dplyr::n_distinct(vec_values[is_common]),
      n_distinct_native = dplyr::n_distinct(vec_values[is_native])
    )

  return(res)
}
