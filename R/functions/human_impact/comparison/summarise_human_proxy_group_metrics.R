#' @title Summarise per-continental-group H1 metrics of the proxy runs
#' @description
#' Combine the spatial and temporal per-continental-group balances of the
#' human-proxy runs into one long table, report an interval only where the
#' group holds enough records or units, and classify the overall rows.
#' @param data_metrics_spatial
#' Data frame with one row per spatial run and columns `analysis`,
#' `record_set`, `gridded_support`, `age_window`, `profile_id`,
#' `human_proxy`, `proxy_support`, and the list column `metric` holding the
#' output of `fit_human_proxy_spatial_group_metric()`.
#' @param data_metrics_temporal
#' Data frame with the same run columns, one row per temporal run, and the
#' list column `metric` holding the output of
#' `summarise_human_proxy_temporal_group_metric()`.
#' @param min_group_records
#' Smallest number of records for which a spatial interval is reported.
#' @param min_group_units
#' Smallest number of continental-group-by-age units for which a temporal
#' interval is reported.
#' @return
#' A tibble with one row per run and level (overall, then each continental
#' group) and columns `analysis`, `record_set`, `gridded_support`,
#' `age_window`, `profile_id`, `human_proxy`, `proxy_support`, `profile`,
#' `aggregation_level` (`"overall"` or `"continental_group"`),
#' `continental_group` (the data value, `"All"` for the overall row),
#' `estimate`, `lwr_95`, `upr_95`, `n_units` (records or units),
#' `min_units` (the minimum for an interval at that scale),
#' `n_human_greater`, `n_strata` (`NA` for temporal rows), `n_bootstrap`,
#' `n_failed_replicates`, `interval_status`, and `outcome_class`.
#' @details
#' `estimate` is the dbMEM-adjusted balance (spatial) or the pooled
#' difference (temporal). `interval_status` is `"too_few_units"` when
#' `n_units` is below the minimum of its scale, `"not_estimated"` when a
#' bound is not finite, and `"estimated"` otherwise; the bounds are set to
#' `NA` unless the status is `"estimated"`. `outcome_class` comes from
#' `classify_human_climate_outcome()` for overall rows and is `NA` for
#' group rows, because the outcome classes are defined for the overall
#' metric only. For the temporal scale, `n_units` counts the units with a
#' positive zero-truncated total, which are the units that enter the pooled
#' estimate; the block bootstrap resamples all units of the group.
#' @examples
#' \dontrun{
#' summarise_human_proxy_group_metrics(
#'   data_metrics_spatial = data_spatial,
#'   data_metrics_temporal = data_temporal,
#'   min_group_records = 10L,
#'   min_group_units = 6L
#' )
#' }
summarise_human_proxy_group_metrics <- function(
  data_metrics_spatial,
  data_metrics_temporal,
  min_group_records,
  min_group_units
) {
  vec_run_columns <-
    c(
      "analysis", "record_set", "gridded_support", "age_window",
      "profile_id", "human_proxy", "proxy_support"
    )

  assertthat::assert_that(
    is.data.frame(data_metrics_spatial),
    all(c(vec_run_columns, "metric") %in% names(data_metrics_spatial)),
    msg = stringr::str_c(
      "'data_metrics_spatial' must be a data frame with the run columns ",
      "and the list column metric."
    )
  )

  assertthat::assert_that(
    is.data.frame(data_metrics_temporal),
    all(c(vec_run_columns, "metric") %in% names(data_metrics_temporal)),
    msg = stringr::str_c(
      "'data_metrics_temporal' must be a data frame with the run columns ",
      "and the list column metric."
    )
  )

  assertthat::assert_that(
    is.numeric(min_group_records),
    length(min_group_records) == 1L,
    min_group_records >= 1,
    msg = "'min_group_records' must be one number of at least 1."
  )

  assertthat::assert_that(
    is.numeric(min_group_units),
    length(min_group_units) == 1L,
    min_group_units >= 1,
    msg = "'min_group_units' must be one number of at least 1."
  )

  data_spatial <-
    data_metrics_spatial |>
    dplyr::select(dplyr::all_of(c(vec_run_columns, "metric"))) |>
    tidyr::unnest(cols = dplyr::all_of("metric")) |>
    dplyr::mutate(
      estimate = .data[["adjusted_balance"]],
      n_units = .data[["n_records"]],
      n_human_greater = .data[["n_human_dominant"]],
      min_units = min_group_records
    )

  data_temporal <-
    data_metrics_temporal |>
    dplyr::select(dplyr::all_of(c(vec_run_columns, "metric"))) |>
    tidyr::unnest(cols = dplyr::all_of("metric")) |>
    dplyr::mutate(
      estimate = .data[["pooled_difference"]],
      n_strata = NA_integer_,
      min_units = min_group_units
    )

  res <-
    dplyr::bind_rows(data_spatial, data_temporal) |>
    dplyr::mutate(
      interval_status = dplyr::case_when(
        .data[["n_units"]] < .data[["min_units"]] ~ "too_few_units",
        !is.finite(.data[["lwr_95"]]) | !is.finite(.data[["upr_95"]]) ~
          "not_estimated",
        .default = "estimated"
      ),
      lwr_95 = dplyr::if_else(
        condition = .data[["interval_status"]] == "estimated",
        true = .data[["lwr_95"]],
        false = NA_real_
      ),
      upr_95 = dplyr::if_else(
        condition = .data[["interval_status"]] == "estimated",
        true = .data[["upr_95"]],
        false = NA_real_
      ),
      outcome_class = dplyr::if_else(
        condition = .data[["aggregation_level"]] == "overall",
        true = classify_human_climate_outcome(
          lwr = .data[["lwr_95"]],
          upr = .data[["upr_95"]]
        ),
        false = NA_character_
      ),
      aggregation_level = dplyr::if_else(
        condition = .data[["aggregation_level"]] == "overall",
        true = "overall",
        false = "continental_group"
      )
    ) |>
    dplyr::rename(continental_group = "region") |>
    dplyr::select(
      dplyr::all_of(c(
        vec_run_columns, "profile", "aggregation_level",
        "continental_group", "estimate", "lwr_95", "upr_95", "n_units",
        "min_units", "n_human_greater", "n_strata", "n_bootstrap",
        "n_failed_replicates", "interval_status", "outcome_class"
      ))
    )

  return(res)
}
