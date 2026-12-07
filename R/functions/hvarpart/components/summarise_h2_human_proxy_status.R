#' @title Summarise the status of every H2 human-proxy run and group
#' @description
#' Record, per run and group, the design, the fit, whether the group enters
#' the decision metric, and whether it uses a predictor model accepted
#' despite a failed evaluation.
#' @param data_fits
#' Data frame of fitted runs with one row per run and group and columns
#' `profile_id`, `human_proxy`, `human_predictor`, `age_window`, `window_id`,
#' `region`, `climatezone`, `n_ages`, `climate_set`,
#' `is_constant_observed_proxy`, `is_estimable_design`,
#' `design_exclusion_reason`, and `fit_error`.
#' @param data_importance
#' Data frame of HVarPart contributions with columns `profile_id`, `region`,
#' `climatezone`, and logical `is_importance_eligible`.
#' @param data_accepted_models
#' Data frame with one row per accepted model and columns `variable`,
#' `region`, and `climatezone`.
#' @param climate_predictors
#' Non-empty character vector of the climate candidate variables.
#' @return
#' A tibble with the listed columns of `data_fits`, then
#' `is_importance_eligible`, `is_estimable` (estimable design and eligible
#' importance), and `has_accepted_predictor_model`, sorted by profile,
#' region, and climate zone.
#' @examples
#' \dontrun{
#' summarise_h2_human_proxy_status(
#'   data_fits = data_h2_proxy_fits,
#'   data_importance = data_h2_proxy_importance,
#'   data_accepted_models = data_h2_proxy_accepted_models,
#'   climate_predictors = c("temp_annual", "temp_cold")
#' )
#' }
summarise_h2_human_proxy_status <- function(
  data_fits,
  data_importance,
  data_accepted_models,
  climate_predictors
) {
  vec_fit_columns <-
    c(
      "profile_id", "human_proxy", "human_predictor", "age_window",
      "window_id", "region", "climatezone", "n_ages", "climate_set",
      "is_constant_observed_proxy", "is_estimable_design",
      "design_exclusion_reason", "fit_error"
    )

  vec_group_keys <-
    c("profile_id", "region", "climatezone")

  assertthat::assert_that(
    is.data.frame(data_fits),
    all(vec_fit_columns %in% names(data_fits)),
    msg = "`data_fits` must contain the run, group, design, and fit columns."
  )

  assertthat::assert_that(
    is.data.frame(data_importance),
    all(c(vec_group_keys, "is_importance_eligible") %in%
      names(data_importance)),
    msg = stringr::str_c(
      "`data_importance` must contain `profile_id`, `region`,",
      "`climatezone`, and `is_importance_eligible`.",
      sep = " "
    )
  )

  data_eligibility <-
    data_importance |>
    dplyr::summarise(
      is_importance_eligible = all(.data[["is_importance_eligible"]]),
      .by = dplyr::all_of(vec_group_keys)
    )

  res <-
    data_fits |>
    dplyr::select(dplyr::all_of(vec_fit_columns)) |>
    dplyr::left_join(
      data_eligibility,
      by = dplyr::join_by("profile_id", "region", "climatezone")
    ) |>
    dplyr::mutate(
      is_estimable = .data[["is_estimable_design"]] &
        dplyr::coalesce(.data[["is_importance_eligible"]], FALSE)
    ) |>
    classify_human_proxy_accepted_model_use(
      data_accepted_models = data_accepted_models,
      climate_predictors = climate_predictors
    ) |>
    dplyr::arrange(
      .data[["profile_id"]], .data[["region"]], .data[["climatezone"]]
    ) |>
    tibble::as_tibble()

  return(res)
}
