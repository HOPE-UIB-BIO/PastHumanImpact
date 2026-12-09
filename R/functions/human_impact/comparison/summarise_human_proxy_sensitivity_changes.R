#' @title Summarise how a sensitivity changes the human-proxy decision metric
#' @description
#' Pair every sensitivity decision metric with its reference metric and
#' report the change in the balance, in the share and number of units where
#' human exceeds climate, and whether the outcome class changes.
#' @param data_sensitivity
#' Data frame of sensitivity metrics with the `key_columns` and `estimate`,
#' `lwr_95`, `upr_95`, `n_units`, and `n_human_greater`.
#' @param data_reference
#' Data frame of reference metrics with the same columns. Each key occurs at
#' most once.
#' @param key_columns
#' Character vector of columns pairing a sensitivity metric with its
#' reference.
#' @return
#' Tibble with one row per sensitivity metric: the key columns, then for
#' `reference_` and `sensitivity_` each of `estimate`, `lwr_95`, `upr_95`,
#' `n_units`, `n_human_greater`, `share_human_greater`
#' (`n_human_greater / n_units`), and `outcome_class`, then
#' `change_estimate`, `change_share_human_greater`,
#' `change_n_human_greater` (sensitivity minus reference), and
#' `class_changes` (logical, `NA` when either class is missing).
#' @details
#' Classes come from `classify_human_climate_outcome()`. A sensitivity
#' metric without a reference keeps `NA` reference columns. Duplicated keys
#' in either input are an error.
#' @examples
#' \dontrun{
#' summarise_human_proxy_sensitivity_changes(
#'   sensitivity, reference, c("analysis", "human_proxy", "profile")
#' )
#' }
summarise_human_proxy_sensitivity_changes <- function(
  data_sensitivity,
  data_reference,
  key_columns
) {
  vec_metric_columns <-
    c("estimate", "lwr_95", "upr_95", "n_units", "n_human_greater")

  assertthat::assert_that(
    is.character(key_columns),
    length(key_columns) > 0L,
    is.data.frame(data_sensitivity),
    all(c(key_columns, vec_metric_columns) %in% names(data_sensitivity)),
    is.data.frame(data_reference),
    all(c(key_columns, vec_metric_columns) %in% names(data_reference)),
    msg = "Sensitivity-change inputs do not satisfy the contract."
  )

  if (
    anyDuplicated(data_sensitivity[key_columns]) > 0L ||
      anyDuplicated(data_reference[key_columns]) > 0L
  ) {
    cli::cli_abort("Duplicated keys in the sensitivity or reference metrics.")
  }

  data_reference_metrics <-
    data_reference |>
    dplyr::select(dplyr::all_of(c(key_columns, vec_metric_columns))) |>
    dplyr::mutate(
      share_human_greater = dplyr::if_else(
        .data[["n_units"]] > 0,
        .data[["n_human_greater"]] / .data[["n_units"]],
        NA_real_
      ),
      outcome_class = classify_human_climate_outcome(
        lwr = .data[["lwr_95"]],
        upr = .data[["upr_95"]]
      )
    ) |>
    dplyr::rename_with(
      .fn = ~ stringr::str_c("reference_", .x),
      .cols = -dplyr::all_of(key_columns)
    )

  res <-
    data_sensitivity |>
    dplyr::select(dplyr::all_of(c(key_columns, vec_metric_columns))) |>
    dplyr::mutate(
      share_human_greater = dplyr::if_else(
        .data[["n_units"]] > 0,
        .data[["n_human_greater"]] / .data[["n_units"]],
        NA_real_
      ),
      outcome_class = classify_human_climate_outcome(
        lwr = .data[["lwr_95"]],
        upr = .data[["upr_95"]]
      )
    ) |>
    dplyr::rename_with(
      .fn = ~ stringr::str_c("sensitivity_", .x),
      .cols = -dplyr::all_of(key_columns)
    ) |>
    dplyr::left_join(
      data_reference_metrics,
      by = key_columns,
      relationship = "one-to-one"
    ) |>
    dplyr::relocate(
      dplyr::starts_with("reference_"),
      .after = dplyr::all_of(key_columns)
    ) |>
    dplyr::mutate(
      change_estimate =
        .data[["sensitivity_estimate"]] - .data[["reference_estimate"]],
      change_share_human_greater =
        .data[["sensitivity_share_human_greater"]] -
          .data[["reference_share_human_greater"]],
      change_n_human_greater =
        .data[["sensitivity_n_human_greater"]] -
          .data[["reference_n_human_greater"]],
      class_changes = dplyr::if_else(
        is.na(.data[["sensitivity_outcome_class"]]) |
          is.na(.data[["reference_outcome_class"]]),
        NA,
        .data[["sensitivity_outcome_class"]] !=
          .data[["reference_outcome_class"]]
      )
    )

  return(res)
}
