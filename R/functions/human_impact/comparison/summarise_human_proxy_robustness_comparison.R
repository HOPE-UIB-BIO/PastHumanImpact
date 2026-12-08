#' @title Compare robustness-check metrics with their baseline runs
#' @description
#' Join standardised decision metrics of a robustness check to the metrics
#' of the matching baseline single-proxy run and flag every change of
#' outcome class (human, climate, or no clear dominance).
#' @param data_metrics
#' Check metrics from `prepare_human_proxy_metric_rows()` with the columns
#' named in `key_columns` and any descriptive columns (for example `check`
#' and `variant`).
#' @param data_baseline
#' Baseline metrics from `prepare_human_proxy_metric_rows()` with the
#' columns named in `key_columns`; one row per key.
#' @param key_columns
#' Columns that identify the matching baseline row.
#' @return
#' `data_metrics` with `baseline_estimate`, `baseline_lwr_95`,
#' `baseline_upr_95`, `baseline_outcome_class`, `baseline_n_units`,
#' `baseline_share_human_greater`, `class_changed` (`NA` when either class is
#' missing), and `is_headline_profile` (`profile == "zero_truncated"`).
#' @details
#' A check row without a baseline row keeps `NA` baseline columns.
#' @examples
#' \dontrun{
#' summarise_human_proxy_robustness_comparison(metrics, baseline)
#' }
summarise_human_proxy_robustness_comparison <- function(
  data_metrics,
  data_baseline,
  key_columns = c("analysis", "human_proxy", "age_window", "profile")
) {
  vec_metric_columns <-
    c(
      "estimate", "lwr_95", "upr_95", "outcome_class", "n_units",
      "share_human_greater"
    )

  assertthat::assert_that(
    is.data.frame(data_metrics),
    all(c(key_columns, vec_metric_columns) %in% names(data_metrics)),
    is.data.frame(data_baseline),
    all(c(key_columns, vec_metric_columns) %in% names(data_baseline)),
    !anyDuplicated(data_baseline[key_columns]),
    "profile" %in% key_columns,
    msg = "Robustness comparison inputs do not satisfy the contract."
  )

  data_reference <-
    data_baseline |>
    dplyr::select(dplyr::all_of(c(key_columns, vec_metric_columns))) |>
    dplyr::rename_with(
      .fn = ~ stringr::str_c("baseline_", .x),
      .cols = dplyr::all_of(vec_metric_columns)
    )

  res <-
    data_metrics |>
    dplyr::left_join(
      data_reference,
      by = dplyr::join_by(!!!rlang::syms(key_columns)),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      class_changed = dplyr::if_else(
        is.na(.data[["outcome_class"]]) |
          is.na(.data[["baseline_outcome_class"]]),
        NA,
        .data[["outcome_class"]] != .data[["baseline_outcome_class"]]
      ),
      is_headline_profile = .data[["profile"]] == "zero_truncated"
    )

  return(res)
}
