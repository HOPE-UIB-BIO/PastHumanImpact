#' @title Summarise pollen sequence and sample retention
#' @description
#' Count the sequences and samples kept by one pollen-count filter, in total,
#' by continental region, and by region and time period, together with the
#' sequences that cover enough ages of the analysis window.
#' @param data_pollen
#' Filtered pollen data (target `data_pollen`) with columns `dataset_id`,
#' `levels` (list of sample tables with column `age`), and the logical
#' `pollen_percentage`.
#' @param data_meta
#' Record metadata with columns `dataset_id` and `region`.
#' @param window_ages
#' Numeric vector of the ages of the analysis window (cal yr BP).
#' @param min_window_ages
#' Integer minimum number of window ages a sequence must cover.
#' @param period_length
#' Positive number of years per time period.
#' @return
#' A list with `total` (one row), `regions` (one row per region), both with
#' `n_sequences`, `n_samples`, `n_percentage_only`, and `n_window_sequences`,
#' and `periods` (`region`, `period_start`, `n_sequences`, `n_samples`).
#' @details
#' A sequence covers a window age when the age lies between its youngest and
#' oldest sample. Records without a region are labelled `"unassigned"`.
#' Periods start at multiples of `period_length`. The function stops with an
#' error when a sequence has no metadata, so the totals always reconcile with
#' the filtered data.
#' @examples
#' \dontrun{
#' summarise_pollen_count_retention(
#'   data_pollen = data_pollen,
#'   data_meta = data_meta,
#'   window_ages = seq(2000, 8000, by = 500),
#'   min_window_ages = 10L,
#'   period_length = 1000
#' )
#' }
summarise_pollen_count_retention <- function(
  data_pollen,
  data_meta,
  window_ages,
  min_window_ages,
  period_length
) {
  assertthat::assert_that(
    is.data.frame(data_pollen),
    all(
      c("dataset_id", "levels", "pollen_percentage") %in% names(data_pollen)
    ),
    is.data.frame(data_meta),
    all(c("dataset_id", "region") %in% names(data_meta)),
    is.numeric(window_ages),
    length(window_ages) > 0L,
    assertthat::is.count(min_window_ages),
    min_window_ages <= length(window_ages),
    assertthat::is.number(period_length),
    period_length > 0,
    msg = "Pollen retention inputs do not satisfy the contract."
  )

  data_regions <-
    data_meta |>
    dplyr::mutate(
      dataset_id = as.character(.data[["dataset_id"]]),
      region = dplyr::coalesce(
        as.character(.data[["region"]]),
        "unassigned"
      )
    ) |>
    dplyr::select(dplyr::all_of(c("dataset_id", "region")))

  vec_missing <-
    setdiff(
      as.character(dplyr::pull(data_pollen, "dataset_id")),
      dplyr::pull(data_regions, "dataset_id")
    )

  if (
    length(vec_missing) > 0L
  ) {
    cli::cli_abort(
      c(
        "Every pollen sequence needs record metadata.",
        "x" = "{length(vec_missing)} sequence{?s} lack{?s/} metadata."
      )
    )
  }

  data_samples <-
    data_pollen |>
    dplyr::mutate(dataset_id = as.character(.data[["dataset_id"]])) |>
    dplyr::mutate(
      age = purrr::map(.data[["levels"]], "age")
    ) |>
    dplyr::select(
      dplyr::all_of(c("dataset_id", "pollen_percentage", "age"))
    ) |>
    dplyr::inner_join(data_regions, by = dplyr::join_by("dataset_id"))

  data_sequences <-
    data_samples |>
    dplyr::mutate(
      n_samples = purrr::map_int(.data[["age"]], length),
      n_window_ages = purrr::map_int(
        .data[["age"]],
        .f = ~ sum(window_ages >= min(.x) & window_ages <= max(.x))
      )
    )

  data_by_region <-
    data_sequences |>
    dplyr::group_by(.data[["region"]]) |>
    dplyr::summarise(
      n_sequences = dplyr::n(),
      n_samples = sum(.data[["n_samples"]]),
      n_percentage_only = sum(.data[["pollen_percentage"]]),
      n_window_sequences = sum(
        .data[["n_window_ages"]] >= min_window_ages
      ),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data[["region"]])

  # Every count is additive over regions.
  data_total <-
    data_by_region |>
    dplyr::summarise(
      dplyr::across(
        .cols = dplyr::starts_with("n_"),
        .fns = sum
      )
    )

  data_periods <-
    data_samples |>
    dplyr::select(dplyr::all_of(c("dataset_id", "region", "age"))) |>
    tidyr::unnest(cols = dplyr::all_of("age")) |>
    dplyr::mutate(
      period_start = floor(.data[["age"]] / period_length) * period_length
    ) |>
    dplyr::group_by(.data[["region"]], .data[["period_start"]]) |>
    dplyr::summarise(
      n_sequences = dplyr::n_distinct(.data[["dataset_id"]]),
      n_samples = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data[["region"]], .data[["period_start"]])

  res <-
    list(
      total = data_total,
      regions = data_by_region,
      periods = data_periods
    )

  return(res)
}
