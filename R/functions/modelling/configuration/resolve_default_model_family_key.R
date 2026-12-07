#' @title Resolve default family key for temporal model variables
#' @description
#' Return the default modelling family key for predictor, event, and PAP
#' variables.
#' @details
#' The human-proxy predictors have an age-varying zero part: square-root SPD
#' (`sqrt_spd`) a hurdle gamma and the land-use fractions (`kk10`,
#' `hyde_3_5_land_use`), which contain exact zeros but no exact ones, a
#' zero-inflated beta. HYDE 3.5 land use has many records that are zero at
#' every age, which separate a record-level intercept in the zero part, so
#' its zero part pools records (`zero_inflated_beta_logit_zero_by_age_pooled`).
#' @param variable Character scalar model variable.
#' @param analysis Character scalar model analysis.
#' @return Character scalar family key.
#' @examples
#' \dontrun{
#' family_key <- resolve_default_model_family_key("n0", "pap_temporal")
#' }
resolve_default_model_family_key <- function(variable, analysis) {
  assertthat::assert_that(
    is.character(variable),
    length(variable) == 1,
    is.character(analysis),
    length(analysis) == 1,
    msg = "`variable` and `analysis` must be character scalars."
  )

  res_family_key <-
    dplyr::case_when(
      analysis == "event_temporal" ~ "bernoulli_logit",
      variable == "sqrt_spd" ~ "hurdle_gamma_log_zero_by_age",
      variable == "kk10" ~ "zero_inflated_beta_logit_zero_by_age",
      variable == "hyde_3_5_land_use" ~
        "zero_inflated_beta_logit_zero_by_age_pooled",
      variable %in% c("spd", "prec_summer", "prec_win") ~ "hurdle_gamma_log",
      variable %in% c("temp_annual", "temp_cold") ~ "gaussian_identity",
      variable %in% c("n0", "n1", "n2", "roc") ~ "gamma_log",
      variable == "n1_minus_n2" ~ "hurdle_gamma_log",
      variable == "dcca_axis_1" ~ "hurdle_gamma_log",
      variable %in% c(
        "n1_divided_by_n0",
        "n2_divided_by_n1",
        "density_diversity",
        "density_turnover"
      ) ~ "zero_one_inflated_beta_logit",
      analysis == "pap_temporal" ~ "student_identity",
      .default = "student_identity"
    )

  return(res_family_key)
}
