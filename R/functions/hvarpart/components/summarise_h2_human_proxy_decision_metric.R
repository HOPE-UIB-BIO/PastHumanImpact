#' @title Summarise the H2 decision metric of one human-proxy run
#' @description
#' Convert the human and climate HVarPart contributions of the estimable
#' region-by-climate-zone groups into the pooled human-minus-climate
#' allocation, with a 95 % stratified bootstrap interval, for the
#' zero-truncated, signed, and exclude-negative profiles.
#' @param data_importance
#' Importance records of eligible groups in long form, with columns
#' `region`, `climatezone`, `predictor` (`human`, `climate`), and
#' `individual`.
#' @param n_bootstrap
#' Number of bootstrap replicates.
#' @param seed
#' Integer random seed.
#' @return
#' A list with `metric`, a tibble with one row per profile and columns
#' `profile`, `pooled_difference`, `lwr_95`, `upr_95`, `mean_difference`,
#' `n_units`, `n_human_greater`, `n_bootstrap`, and `n_failed_replicates`,
#' and `units`, the group-level contributions (`region`, `climatezone`,
#' `human`, `climate`).
#' @details
#' H2 models have no spatial predictor, so the space contribution is zero
#' and the pooled allocation is `sum(h - c) / sum(h + c)` under the profile
#' rules of `compute_pooled_human_climate_allocation()`. Intervals come from
#' `compute_stratified_allocation_bootstrap()`, which resamples groups
#' within continental regions. The function stops with an error when a
#' group lacks the human or the climate contribution or has one twice.
#' @examples
#' \dontrun{
#' summarise_h2_human_proxy_decision_metric(data_importance = data_importance)
#' }
summarise_h2_human_proxy_decision_metric <- function(
  data_importance,
  n_bootstrap = 1999L,
  seed = 1234L
) {
  assertthat::assert_that(
    is.data.frame(data_importance),
    all(c("region", "climatezone", "predictor", "individual") %in%
      names(data_importance)),
    msg = "H2 decision-metric inputs do not satisfy the contract."
  )

  vec_profiles <-
    c("zero_truncated", "signed", "exclude_negative")

  data_unit_checks <-
    data_importance |>
    dplyr::count(
      .data[["region"]], .data[["climatezone"]], .data[["predictor"]]
    ) |>
    dplyr::summarise(
      is_complete = setequal(.data[["predictor"]], c("human", "climate")) &&
        all(.data[["n"]] == 1L),
      .by = c("region", "climatezone")
    )

  if (
    !all(data_unit_checks[["is_complete"]])
  ) {
    cli::cli_abort(
      "Every unit needs exactly one human and one climate contribution."
    )
  }

  data_units_wide <-
    data_importance |>
    dplyr::select(
      dplyr::all_of(c("region", "climatezone", "predictor", "individual"))
    ) |>
    tidyr::pivot_wider(
      names_from = "predictor",
      values_from = "individual"
    )

  res_units <-
    if (
      nrow(data_units_wide) == 0L
    ) {
      tibble::tibble(
        region = character(0),
        climatezone = character(0),
        human = numeric(0),
        climate = numeric(0)
      )
    } else {
      data_units_wide |>
        dplyr::select(
          dplyr::all_of(c("region", "climatezone", "human", "climate"))
        ) |>
        dplyr::arrange(.data[["region"]], .data[["climatezone"]])
    }

  data_pooling <-
    res_units |>
    dplyr::mutate(space = 0)

  data_estimates <-
    compute_pooled_human_climate_allocation(
      data_units = data_pooling,
      profile = vec_profiles
    )

  data_intervals <-
    if (
      nrow(data_pooling) == 0L
    ) {
      tibble::tibble(
        profile = vec_profiles,
        lwr_95 = NA_real_,
        upr_95 = NA_real_,
        n_bootstrap = as.integer(n_bootstrap),
        n_failed_replicates = NA_integer_
      )
    } else {
      compute_stratified_allocation_bootstrap(
        data_units = data_pooling,
        profile = vec_profiles,
        n_bootstrap = n_bootstrap,
        seed = seed
      )
    }

  res_metric <-
    data_estimates |>
    dplyr::left_join(data_intervals, by = dplyr::join_by("profile")) |>
    dplyr::select(
      dplyr::all_of(c(
        "profile", "pooled_difference", "lwr_95", "upr_95",
        "mean_difference", "n_units", "n_human_greater", "n_bootstrap",
        "n_failed_replicates"
      ))
    )

  res <-
    list(
      metric = res_metric,
      units = res_units
    )

  return(res)
}
