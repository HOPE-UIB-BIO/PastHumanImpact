#' @title Select the units of one record set of a human-proxy run
#' @description
#' Keep the estimable units of one run that belong to its record set: the
#' units shared by the three main proxies of a comparison set, or every
#' estimable unit of the run.
#' @param data_units
#' Estimable units of one run: records with `dataset_id` (spatial H1) or
#' continental-group-by-age rows with `region` and `age` (temporal H1).
#' @param data_comparison_units
#' Shared units of the comparison sets, with columns `gridded_support`,
#' `age_window`, `analysis`, and the list column `units` holding the shared
#' units of each set.
#' @param record_set
#' `"shared_records"` or `"all_records"`.
#' @param analysis
#' `"spatial_h1"` or `"temporal_h1"`.
#' @param gridded_support
#' Support of the gridded proxies in the comparison set (used for
#' `"shared_records"` only).
#' @param age_window
#' Age window of the comparison set (used for `"shared_records"` only).
#' @return
#' `data_units` restricted to the shared units for `"shared_records"`, or
#' unchanged for `"all_records"`.
#' @details
#' Units are matched on `dataset_id` (spatial H1) or on `region` and `age`
#' (temporal H1). For `"shared_records"` the function stops with an error
#' unless exactly one comparison set matches `gridded_support`,
#' `age_window`, and `analysis`, and when no unit of `data_units` is
#' shared.
#' @examples
#' \dontrun{
#' select_human_proxy_record_set_units(
#'   data_units = records,
#'   data_comparison_units = data_h1_proxy_comparison_units,
#'   record_set = "shared_records",
#'   analysis = "spatial_h1",
#'   gridded_support = "spd_buffer",
#'   age_window = "common_cohort"
#' )
#' }
select_human_proxy_record_set_units <- function(
  data_units,
  data_comparison_units,
  record_set,
  analysis,
  gridded_support,
  age_window
) {
  assertthat::assert_that(
    assertthat::is.string(record_set),
    record_set %in% c("shared_records", "all_records"),
    msg = "'record_set' must be \"shared_records\" or \"all_records\"."
  )

  assertthat::assert_that(
    assertthat::is.string(analysis),
    analysis %in% c("spatial_h1", "temporal_h1"),
    msg = "'analysis' must be \"spatial_h1\" or \"temporal_h1\"."
  )

  vec_unit_columns <-
    if (
      identical(analysis, "spatial_h1")
    ) {
      "dataset_id"
    } else {
      c("region", "age")
    }

  assertthat::assert_that(
    is.data.frame(data_units),
    all(vec_unit_columns %in% names(data_units)),
    msg = stringr::str_c(
      "'data_units' must be a data frame with the columns ",
      stringr::str_c(vec_unit_columns, collapse = ", "),
      "."
    )
  )

  assertthat::assert_that(
    is.data.frame(data_comparison_units),
    all(c("gridded_support", "age_window", "analysis", "units") %in%
      names(data_comparison_units)),
    msg = stringr::str_c(
      "'data_comparison_units' must be a data frame with the columns ",
      "gridded_support, age_window, analysis, and units."
    )
  )

  if (
    identical(record_set, "all_records")
  ) {
    return(data_units)
  }

  assertthat::assert_that(
    assertthat::is.string(gridded_support),
    assertthat::is.string(age_window),
    msg = "'gridded_support' and 'age_window' must each be one string."
  )

  data_set <-
    data_comparison_units |>
    dplyr::filter(
      .data[["gridded_support"]] == .env[["gridded_support"]],
      .data[["age_window"]] == .env[["age_window"]],
      .data[["analysis"]] == .env[["analysis"]]
    )

  n_sets <-
    nrow(data_set)

  if (
    n_sets != 1L
  ) {
    cli::cli_abort(
      c(
        "Shared units need exactly one comparison set.",
        "x" = "{n_sets} set{?s} match{?es/} the support, window, and scale."
      )
    )
  }

  data_shared <-
    data_set |>
    dplyr::pull("units") |>
    purrr::chuck(1) |>
    dplyr::select(dplyr::all_of(vec_unit_columns))

  res <-
    data_units |>
    dplyr::semi_join(
      data_shared,
      by = dplyr::join_by(!!!vec_unit_columns)
    )

  if (
    nrow(res) == 0L
  ) {
    cli::cli_abort(
      "No unit of the run is in the shared units of its comparison set."
    )
  }

  return(res)
}
