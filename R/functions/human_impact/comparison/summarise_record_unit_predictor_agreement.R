#' @title Summarise the agreement of predictor values between two runs
#' @description
#' Compare the predictor values stored in the record units of two runs on the
#' record-ages present in both, and count how many are identical.
#' @param data_reference
#' Data frame of record units of the reference run with the columns
#' `window_id`, `dataset_id`, and the list-column `data_merge` (one table per
#' record and window with `age` and the value columns).
#' @param data_comparison
#' Data frame of record units of the compared run, in the same format.
#' @param value_columns
#' Character vector of columns in `data_merge` to compare (for example the
#' climate variables and a human-proxy column).
#' @param window_ids
#' Character vector of window identifiers to compare, or `NULL` (default)
#' for every window.
#' @param tolerance
#' Non-negative number. Two values are identical when they differ by at
#' most `tolerance`. The default, `0`, requires exact equality.
#' @return
#' A tibble with one row per value column and the columns `variable`,
#' `n_record_ages_compared`, `n_identical`, `n_missing_mismatch` and
#' `max_abs_difference`.
#' @details
#' A record-age is a combination of `window_id`, `dataset_id`, and `age`
#' present in both runs. Only record-ages with a value in both runs are
#' compared; record-ages missing in exactly one run are counted in
#' `n_missing_mismatch`. `max_abs_difference` is `NA` when nothing could be
#' compared.
#' @examples
#' \dontrun{
#' summarise_record_unit_predictor_agreement(
#'   data_reference = data_units_canonical,
#'   data_comparison = data_units_stricter,
#'   value_columns = c("temp_annual", "spd__spd_buffer"),
#'   window_ids = "common_cohort_2000_8000"
#' )
#' }
summarise_record_unit_predictor_agreement <- function(
  data_reference,
  data_comparison,
  value_columns,
  window_ids = NULL,
  tolerance = 0
) {
  assertthat::assert_that(
    is.data.frame(data_reference),
    is.data.frame(data_comparison),
    all(
      c("window_id", "dataset_id", "data_merge") %in%
        names(data_reference)
    ),
    all(
      c("window_id", "dataset_id", "data_merge") %in%
        names(data_comparison)
    ),
    is.character(value_columns),
    length(value_columns) > 0L,
    is.null(window_ids) || is.character(window_ids),
    assertthat::is.number(tolerance),
    !is.na(tolerance),
    tolerance >= 0,
    msg = "Predictor agreement inputs do not satisfy the contract."
  )

  assertthat::assert_that(
    all(
      purrr::map_lgl(
        c(
          dplyr::pull(data_reference, "data_merge"),
          dplyr::pull(data_comparison, "data_merge")
        ),
        ~ all(c("age", value_columns) %in% names(.x))
      )
    ),
    msg = "Predictor agreement inputs do not satisfy the contract."
  )

  vec_keep_columns <-
    c("window_id", "dataset_id", "age", value_columns)

  data_long <-
    list(reference = data_reference, comparison = data_comparison) |>
    purrr::map(
      .f = ~ {
        data_run <-
          .x

        if (
          !is.null(window_ids)
        ) {
          data_run <-
            dplyr::filter(data_run, .data[["window_id"]] %in% window_ids)
        }

        data_run |>
          dplyr::mutate(dataset_id = as.character(.data[["dataset_id"]])) |>
          dplyr::select(dplyr::all_of(c(
            "window_id", "dataset_id", "data_merge"
          ))) |>
          tidyr::unnest(cols = dplyr::all_of("data_merge")) |>
          dplyr::select(dplyr::all_of(vec_keep_columns)) |>
          tidyr::pivot_longer(
            cols = dplyr::all_of(value_columns),
            names_to = "variable",
            values_to = "value"
          )
      }
    )

  data_joined <-
    dplyr::inner_join(
      data_long[["reference"]],
      data_long[["comparison"]],
      by = dplyr::join_by("window_id", "dataset_id", "age", "variable"),
      suffix = c("_reference", "_comparison")
    ) |>
    dplyr::mutate(
      has_both = !is.na(.data[["value_reference"]]) &
        !is.na(.data[["value_comparison"]]),
      has_one = is.na(.data[["value_reference"]]) !=
        is.na(.data[["value_comparison"]]),
      abs_difference = abs(
        .data[["value_reference"]] - .data[["value_comparison"]]
      )
    )

  res <-
    tibble::tibble(variable = value_columns) |>
    dplyr::left_join(
      data_joined |>
        dplyr::summarise(
          n_record_ages_compared = sum(.data[["has_both"]]),
          n_identical = sum(
            .data[["has_both"]] & .data[["abs_difference"]] <= tolerance,
            na.rm = TRUE
          ),
          n_missing_mismatch = sum(.data[["has_one"]]),
          max_abs_difference = suppressWarnings(
            max(.data[["abs_difference"]], na.rm = TRUE)
          ),
          .by = "variable"
        ),
      by = dplyr::join_by("variable")
    ) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(
          c("n_record_ages_compared", "n_identical", "n_missing_mismatch")
        ),
        ~ as.integer(dplyr::coalesce(.x, 0L))
      ),
      max_abs_difference = dplyr::if_else(
        is.finite(.data[["max_abs_difference"]]),
        .data[["max_abs_difference"]],
        NA_real_
      )
    )

  return(res)
}
