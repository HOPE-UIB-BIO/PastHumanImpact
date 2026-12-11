#' @title Validate the overall rows of the per-group H1 metrics
#' @description
#' Check that the overall rows of the per-continental-group metrics
#' reproduce the decision metrics of the same runs and record sets, and stop
#' with an error when they do not.
#' @param data_group_metrics
#' Output of `summarise_human_proxy_group_metrics()`.
#' @param data_outcome_metrics
#' Long decision-metric table with columns `analysis`, `profile_id`,
#' `gridded_support`, `age_window`, `record_set`, `profile`, `estimate`,
#' `lwr_95`, `upr_95`, and `n_units`.
#' @param tolerance
#' Largest allowed absolute difference of the estimate and of each bound.
#' @return
#' A tibble with one row per overall row of `data_group_metrics` and
#' columns `analysis`, `profile_id`, `gridded_support`, `age_window`,
#' `record_set`, `profile`, `max_abs_difference` (largest absolute
#' difference over the estimate and both bounds), `is_same_n_units`, and
#' `is_reproduced`.
#' @details
#' Rows are matched on `analysis`, `profile_id`, `gridded_support`,
#' `age_window`, `record_set`, and `profile`. The function stops with an
#' error when an overall row has no match or more than one, when its number
#' of units differs, or when a difference exceeds `tolerance`. Two missing
#' bounds count as equal.
#' @examples
#' \dontrun{
#' validate_human_proxy_group_metrics(
#'   data_group_metrics = table_group_metrics,
#'   data_outcome_metrics = table_outcome_metrics,
#'   tolerance = 1e-10
#' )
#' }
validate_human_proxy_group_metrics <- function(
  data_group_metrics,
  data_outcome_metrics,
  tolerance = 1e-10
) {
  vec_keys <-
    c(
      "analysis", "profile_id", "gridded_support", "age_window",
      "record_set", "profile"
    )

  vec_values <-
    c("estimate", "lwr_95", "upr_95", "n_units")

  assertthat::assert_that(
    is.data.frame(data_group_metrics),
    all(c(vec_keys, vec_values, "aggregation_level") %in%
      names(data_group_metrics)),
    msg = stringr::str_c(
      "'data_group_metrics' must be an output of ",
      "summarise_human_proxy_group_metrics()."
    )
  )

  assertthat::assert_that(
    is.data.frame(data_outcome_metrics),
    all(c(vec_keys, vec_values) %in% names(data_outcome_metrics)),
    msg = stringr::str_c(
      "'data_outcome_metrics' must be a data frame with the columns ",
      stringr::str_c(c(vec_keys, vec_values), collapse = ", "),
      "."
    )
  )

  assertthat::assert_that(
    is.numeric(tolerance),
    length(tolerance) == 1L,
    tolerance >= 0,
    msg = "'tolerance' must be one non-negative number."
  )

  data_overall <-
    data_group_metrics |>
    dplyr::filter(.data[["aggregation_level"]] == "overall") |>
    dplyr::select(dplyr::all_of(c(vec_keys, vec_values)))

  data_reference <-
    data_outcome_metrics |>
    dplyr::select(dplyr::all_of(c(vec_keys, vec_values))) |>
    dplyr::rename_with(
      .fn = ~ stringr::str_c(.x, "_reference"),
      .cols = dplyr::all_of(vec_values)
    )

  join_keys <-
    dplyr::join_by(
      "analysis", "profile_id", "gridded_support", "age_window",
      "record_set", "profile"
    )

  data_matches <-
    data_overall |>
    dplyr::left_join(
      data_reference |>
        dplyr::count(
          dplyr::across(dplyr::all_of(vec_keys)),
          name = "n_match"
        ),
      by = join_keys
    )

  vec_unmatched <-
    data_matches |>
    dplyr::filter(
      is.na(.data[["n_match"]]) | .data[["n_match"]] != 1L
    ) |>
    dplyr::pull("profile_id")

  if (
    length(vec_unmatched) > 0L
  ) {
    cli::cli_abort(
      c(
        "Every overall row needs exactly one decision metric.",
        "x" = "Runs without exactly one match: {unique(vec_unmatched)}."
      )
    )
  }

  # Two missing values count as equal; one missing value gives NA, which
  #   is not reproduced.
  res <-
    data_overall |>
    dplyr::inner_join(
      data_reference,
      by = join_keys
    ) |>
    dplyr::mutate(
      difference_estimate = dplyr::if_else(
        condition = is.na(.data[["estimate"]]) &
          is.na(.data[["estimate_reference"]]),
        true = 0,
        false = abs(.data[["estimate"]] - .data[["estimate_reference"]])
      ),
      difference_lwr_95 = dplyr::if_else(
        condition = is.na(.data[["lwr_95"]]) &
          is.na(.data[["lwr_95_reference"]]),
        true = 0,
        false = abs(.data[["lwr_95"]] - .data[["lwr_95_reference"]])
      ),
      difference_upr_95 = dplyr::if_else(
        condition = is.na(.data[["upr_95"]]) &
          is.na(.data[["upr_95_reference"]]),
        true = 0,
        false = abs(.data[["upr_95"]] - .data[["upr_95_reference"]])
      ),
      max_abs_difference = pmax(
        .data[["difference_estimate"]],
        .data[["difference_lwr_95"]],
        .data[["difference_upr_95"]]
      ),
      is_same_n_units = .data[["n_units"]] == .data[["n_units_reference"]],
      is_reproduced = dplyr::coalesce(
        .data[["max_abs_difference"]] <= tolerance,
        FALSE
      ) &
        dplyr::coalesce(.data[["is_same_n_units"]], FALSE)
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        vec_keys, "max_abs_difference", "is_same_n_units", "is_reproduced"
      ))
    )

  if (
    !all(dplyr::pull(res, "is_reproduced"))
  ) {
    vec_failed <-
      res |>
      dplyr::filter(!.data[["is_reproduced"]]) |>
      dplyr::pull("profile_id")

    cli::cli_abort(
      c(
        "The overall rows do not reproduce the decision metrics.",
        "x" = "Runs that differ: {unique(vec_failed)}."
      )
    )
  }

  return(res)
}
