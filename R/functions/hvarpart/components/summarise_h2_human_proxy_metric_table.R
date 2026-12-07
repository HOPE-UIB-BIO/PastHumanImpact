#' @title Summarise the H2 decision metrics as one reporting table
#' @description
#' Unnest the decision metrics of every profile and group set and attach the
#' proxy and window of each profile.
#' @param data_metrics
#' Data frame with columns `profile_id`, `group_set`, and `result`, as
#' returned by `compute_h2_human_proxy_metrics()`.
#' @param data_windows
#' Data frame with one row per profile and columns `profile_id`,
#' `human_proxy`, `human_predictor`, `age_window`, and `window_id`.
#' @return
#' A tibble with columns `analysis` (`"h2"`), `profile_id`, `human_proxy`,
#' `human_predictor`, `age_window`, `window_id`, `group_set`, `profile`,
#' `estimate`, `lwr_95`, `upr_95`, `mean_difference`, `n_units`,
#' `n_human_greater`, `n_bootstrap`, and `n_failed_replicates`, one row per
#' profile, group set, and allocation profile, sorted by group set, proxy,
#' window, and allocation profile.
#' @examples
#' \dontrun{
#' summarise_h2_human_proxy_metric_table(
#'   data_metrics = data_h2_proxy_metrics,
#'   data_windows = data_h2_proxy_windows
#' )
#' }
summarise_h2_human_proxy_metric_table <- function(
  data_metrics,
  data_windows
) {
  assertthat::assert_that(
    is.data.frame(data_metrics),
    all(c("profile_id", "group_set", "result") %in% names(data_metrics)),
    msg = "`data_metrics` must contain `profile_id`, `group_set`, and `result`."
  )

  assertthat::assert_that(
    is.data.frame(data_windows),
    all(c(
      "profile_id", "human_proxy", "human_predictor", "age_window",
      "window_id"
    ) %in% names(data_windows)),
    msg = stringr::str_c(
      "`data_windows` must contain `profile_id`, `human_proxy`,",
      "`human_predictor`, `age_window`, and `window_id`.",
      sep = " "
    )
  )

  res <-
    data_metrics |>
    dplyr::mutate(metric = purrr::map(.data[["result"]], "metric")) |>
    dplyr::select(-dplyr::all_of("result")) |>
    tidyr::unnest(cols = dplyr::all_of("metric")) |>
    dplyr::left_join(
      data_windows,
      by = dplyr::join_by("profile_id")
    ) |>
    dplyr::mutate(
      analysis = "h2",
      estimate = .data[["pooled_difference"]]
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "analysis", "profile_id", "human_proxy", "human_predictor",
        "age_window", "window_id", "group_set", "profile", "estimate",
        "lwr_95", "upr_95", "mean_difference", "n_units", "n_human_greater",
        "n_bootstrap", "n_failed_replicates"
      ))
    ) |>
    dplyr::arrange(
      .data[["group_set"]], .data[["human_proxy"]],
      .data[["age_window"]], .data[["profile"]]
    ) |>
    tibble::as_tibble()

  return(res)
}
