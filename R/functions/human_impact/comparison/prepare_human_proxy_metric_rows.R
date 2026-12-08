#' @title Prepare human-proxy decision metrics in one row format
#' @description
#' Standardise spatial and temporal H1 decision-metric rows to common
#' estimate, interval, and count columns, as in the human-proxy outcome
#' metrics.
#' @param data_metric
#' Decision-metric rows with either the spatial columns `adjusted_balance`,
#' `n_records`, and `n_human_dominant` or the temporal columns
#' `pooled_difference`, `n_units`, and `n_human_greater`, plus `lwr_95` and
#' `upr_95`. Rows of both kinds may be mixed.
#' @return
#' `data_metric` without the scale-specific columns and with `estimate`,
#' `lwr_95`, `upr_95`, `n_units`, `n_human_greater`, `share_human_greater`
#' (`n_human_greater / n_units`), and `outcome_class` (from
#' `classify_human_climate_outcome()`).
#' @details
#' `mean_difference`, `n_bootstrap`, `n_failed_replicates`, `fit_status`,
#' and `error_message` are kept when present.
#' @examples
#' \dontrun{
#' prepare_human_proxy_metric_rows(table_decision_metric)
#' }
prepare_human_proxy_metric_rows <- function(data_metric) {
  vec_spatial <-
    c("adjusted_balance", "n_records", "n_human_dominant")

  vec_temporal <-
    c("pooled_difference", "n_units", "n_human_greater")

  assertthat::assert_that(
    is.data.frame(data_metric),
    all(c("lwr_95", "upr_95") %in% names(data_metric)),
    all(vec_spatial %in% names(data_metric)) ||
      all(vec_temporal %in% names(data_metric)),
    msg = "Decision-metric rows do not satisfy the contract."
  )

  list_missing <-
    setdiff(c(vec_spatial, vec_temporal), names(data_metric)) |>
    rlang::set_names() |>
    purrr::map(
      .f = ~ NA_real_
    )

  res <-
    data_metric |>
    dplyr::mutate(!!!list_missing) |>
    dplyr::mutate(
      estimate = dplyr::coalesce(
        as.numeric(.data[["adjusted_balance"]]),
        as.numeric(.data[["pooled_difference"]])
      ),
      n_units_value = dplyr::coalesce(
        as.integer(.data[["n_records"]]),
        as.integer(.data[["n_units"]])
      ),
      n_human_value = dplyr::coalesce(
        as.integer(.data[["n_human_dominant"]]),
        as.integer(.data[["n_human_greater"]])
      )
    ) |>
    dplyr::select(-dplyr::all_of(c(vec_spatial, vec_temporal))) |>
    dplyr::rename(
      n_units = "n_units_value",
      n_human_greater = "n_human_value"
    ) |>
    dplyr::mutate(
      share_human_greater = dplyr::if_else(
        .data[["n_units"]] > 0L,
        .data[["n_human_greater"]] / .data[["n_units"]],
        NA_real_
      ),
      outcome_class = classify_human_climate_outcome(
        lwr = .data[["lwr_95"]],
        upr = .data[["upr_95"]]
      )
    ) |>
    dplyr::relocate(
      dplyr::all_of(c(
        "estimate", "lwr_95", "upr_95", "outcome_class", "n_units",
        "n_human_greater", "share_human_greater"
      )),
      .after = dplyr::last_col()
    )

  return(res)
}
