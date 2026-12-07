#' @title Build the age-varying zero part of a temporal model formula
#' @description
#' Return the distributional formula for the zero part of the families whose
#' probability of an exact zero changes with age: the zero-inflation
#' probability `zi` of the zero-inflated beta and the hurdle probability `hu`
#' of the hurdle gamma.
#' @param family_key
#' Character scalar family key, as used by `resolve_model_family()`.
#' @param x_var
#' Name of the standardised age column.
#' @param group_var
#' Name of the record grouping column.
#' @param smooth_basis
#' Smooth basis of the age smooth, `"cr"` or `"tp"`.
#' @param sel_k
#' Positive integer basis dimension of the age smooth.
#' @return
#' A character scalar such as
#' `"zi ~ s(age_ka_scaled, k = 8, bs = 'cr') + (1 | dataset_id)"`, or
#' `NA_character_` when the family has no age-varying zero part.
#' @details
#' Only `zero_inflated_beta_logit_zero_by_age` (part `zi`),
#' `hurdle_gamma_log_zero_by_age` (part `hu`), and
#' `zero_inflated_beta_logit_zero_by_age_pooled` (part `zi`) have an
#' age-varying zero part: a common age smooth on the scale of the link, plus,
#' except for the pooled key, a record-level random intercept, so records
#' that are zero throughout keep a high probability of zero. The pooled key
#' omits that intercept, which is not identified when many records are zero
#' at every age. Every other family keeps a constant zero part.
#' @examples
#' build_zero_part_formula(
#'   family_key = "zero_inflated_beta_logit_zero_by_age",
#'   x_var = "age_ka_scaled",
#'   group_var = "dataset_id"
#' )
build_zero_part_formula <- function(
  family_key,
  x_var,
  group_var,
  smooth_basis = "cr",
  sel_k = 8
) {
  assertthat::assert_that(
    is.character(family_key),
    length(family_key) == 1L,
    !is.na(family_key),
    msg = "`family_key` must be a single character value."
  )

  assertthat::assert_that(
    is.character(x_var),
    length(x_var) == 1L,
    is.character(group_var),
    length(group_var) == 1L,
    msg = "`x_var` and `group_var` must be character scalars."
  )

  assertthat::assert_that(
    is.character(smooth_basis),
    length(smooth_basis) == 1L,
    smooth_basis %in% c("cr", "tp"),
    msg = "`smooth_basis` must be \"cr\" or \"tp\"."
  )

  assertthat::assert_that(
    assertthat::is.count(sel_k),
    msg = "`sel_k` must be a positive integer."
  )

  vec_zero_parts <-
    c(
      zero_inflated_beta_logit_zero_by_age = "zi",
      hurdle_gamma_log_zero_by_age = "hu",
      zero_inflated_beta_logit_zero_by_age_pooled = "zi"
    )

  vec_pooled_keys <-
    "zero_inflated_beta_logit_zero_by_age_pooled"

  if (
    !family_key %in% names(vec_zero_parts)
  ) {
    return(NA_character_)
  }

  text_group <-
    if (
      family_key %in% vec_pooled_keys
    ) {
      ""
    } else {
      stringr::str_glue(" + (1 | {group_var})")
    }

  res <-
    stringr::str_glue(
      "{vec_zero_parts[[family_key]]} ~ ",
      "s({x_var}, k = {sel_k}, bs = '{smooth_basis}')",
      "{text_group}"
    ) |>
    as.character()

  return(res)
}
