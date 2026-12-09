#' @title Summarise dbMEM-adjusted balances across thinning repetitions
#' @description
#' Reduce the per-repetition adjusted balances of spatial thinning to one
#' row per thinning distance and profile: the median, the 2.5th and 97.5th
#' percentiles across repetitions, and the agreement in sign with the
#' balance on all records.
#' @param data_subset_metrics
#' Per-subset metric rows with columns `check`, `distance_km`, `profile`,
#' `adjusted_balance`, `n_records`, and `n_human_dominant`; rows with
#' `check != "thinning"` are ignored.
#' @param data_full_estimates
#' Balance on all records per profile, with columns `profile` and
#' `adjusted_balance`.
#' @return
#' A tibble with columns `distance_km`, `profile`, `n_repetitions`,
#' `adjusted_balance` (median), `lwr_95` and `upr_95` (2.5th and 97.5th
#' percentiles across repetitions), `n_records` and `n_human_dominant`
#' (medians, rounded down), `full_balance`, and `share_same_sign` (share of
#' repetitions whose balance has the sign of `full_balance`).
#' @details
#' The percentile range describes how the estimate varies with the thinned
#' record set; it is not a sampling interval. Non-finite repetitions are
#' dropped before summarising.
#' @examples
#' \dontrun{
#' summarise_spatial_thinning_metrics(subset_metrics, full_estimates)
#' }
summarise_spatial_thinning_metrics <- function(
  data_subset_metrics,
  data_full_estimates
) {
  assertthat::assert_that(
    is.data.frame(data_subset_metrics),
    all(c("check", "distance_km", "profile", "adjusted_balance",
      "n_records", "n_human_dominant") %in% names(data_subset_metrics)),
    is.data.frame(data_full_estimates),
    all(c("profile", "adjusted_balance") %in% names(data_full_estimates)),
    !anyDuplicated(data_full_estimates[["profile"]]),
    msg = "Thinning summary inputs do not satisfy the contract."
  )

  data_full <-
    data_full_estimates |>
    dplyr::select(dplyr::all_of(c("profile", "adjusted_balance"))) |>
    dplyr::rename(full_balance = "adjusted_balance")

  res <-
    data_subset_metrics |>
    dplyr::filter(
      .data[["check"]] == "thinning",
      is.finite(.data[["adjusted_balance"]])
    ) |>
    dplyr::left_join(
      data_full,
      by = dplyr::join_by("profile"),
      relationship = "many-to-one"
    ) |>
    dplyr::summarise(
      n_repetitions = dplyr::n(),
      lwr_95 = stats::quantile(
        .data[["adjusted_balance"]],
        probs = 0.025,
        names = FALSE
      ),
      upr_95 = stats::quantile(
        .data[["adjusted_balance"]],
        probs = 0.975,
        names = FALSE
      ),
      n_records = as.integer(floor(stats::median(.data[["n_records"]]))),
      n_human_dominant = as.integer(
        floor(stats::median(.data[["n_human_dominant"]]))
      ),
      share_same_sign = mean(
        sign(.data[["adjusted_balance"]]) == sign(.data[["full_balance"]])
      ),
      full_balance = dplyr::first(.data[["full_balance"]]),
      adjusted_balance = stats::median(.data[["adjusted_balance"]]),
      .by = c("distance_km", "profile")
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "distance_km", "profile", "n_repetitions", "adjusted_balance",
        "lwr_95", "upr_95", "n_records", "n_human_dominant",
        "full_balance", "share_same_sign"
      ))
    ) |>
    dplyr::arrange(.data[["distance_km"]], .data[["profile"]])

  return(res)
}
