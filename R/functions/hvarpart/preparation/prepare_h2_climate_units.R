#' @title Prepare the climate-only H2 units of every age window
#' @description
#' Build one climate-only H2 design per age window and region-by-climate-zone
#' group, before any human proxy is attached, so the climate predictors can
#' be selected once per unit and reused by every human-proxy run of the same
#' window.
#' @param data_predictors
#' Predicted predictor trends with columns `region`, `climatezone`,
#' `variable`, `age`, and `value`.
#' @param list_m2
#' Named list of m2 tables (columns `region`, `climatezone`, and `m2`), one
#' per age-window type (for example `common_cohort` and `native`).
#' @param data_windows
#' Data frame with columns `age_window`, `window_id`, `age_from`, and
#' `age_to`.
#' @param climate_predictors
#' Character vector of climate candidates.
#' @return
#' A tibble with one row per distinct window and group and columns
#' `age_window`, `window_id`, `region`, `climatezone`, `data_merge` (age and
#' climate candidates), `m2` (aligned to the ages of `data_merge`), and
#' `n_ages` (integer number of rows of `data_merge`).
#' @details
#' Each window uses the m2 table named by its `age_window` and is passed to
#' `prepare_h2_hvarpart_data()` with `human_predictor = NULL`.
#' @examples
#' \dontrun{
#' prepare_h2_climate_units(
#'   data_predictors = data_predictions,
#'   list_m2 = list(common_cohort = data_m2),
#'   data_windows = data_windows
#' )
#' }
prepare_h2_climate_units <- function(
  data_predictors,
  list_m2,
  data_windows,
  climate_predictors = c(
    "temp_annual", "temp_cold", "prec_summer", "prec_win"
  )
) {
  assertthat::assert_that(
    is.data.frame(data_windows),
    all(c("age_window", "window_id", "age_from", "age_to") %in%
      names(data_windows)),
    msg = stringr::str_c(
      "`data_windows` must contain `age_window`, `window_id`, `age_from`,",
      "and `age_to`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.list(list_m2),
    all(data_windows[["age_window"]] %in% names(list_m2)),
    msg = "`list_m2` must have an m2 table named by every `age_window`."
  )

  data_unique_windows <-
    data_windows |>
    dplyr::distinct(
      dplyr::across(
        dplyr::all_of(c("age_window", "window_id", "age_from", "age_to"))
      )
    )

  assertthat::assert_that(
    !anyDuplicated(data_unique_windows[c("age_window", "window_id")]),
    msg = "`data_windows` must give one age range per `window_id`."
  )

  res <-
    data_unique_windows |>
    purrr::pmap(
      .f = ~ {
        age_window <-
          ..1

        window_id <-
          ..2

        age_from <-
          ..3

        age_to <-
          ..4

        prepare_h2_hvarpart_data(
          data_predictors = data_predictors,
          data_m2 = list_m2[[age_window]],
          human_predictor = NULL,
          climate_predictors = climate_predictors,
          age_from = age_from,
          age_to = age_to
        ) |>
          dplyr::mutate(
            age_window = age_window,
            window_id = window_id
          )
      }
    ) |>
    dplyr::bind_rows() |>
    dplyr::mutate(
      n_ages = purrr::map_int(.data[["data_merge"]], nrow)
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "age_window", "window_id", "region", "climatezone", "data_merge",
        "m2", "n_ages"
      ))
    ) |>
    tibble::as_tibble()

  return(res)
}
