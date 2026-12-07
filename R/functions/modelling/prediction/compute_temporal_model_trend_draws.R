#' @title Compute posterior draws of a temporal model's group trend
#' @description
#' Compute, for each posterior draw, the equal-weighted mean of the expected
#' values of all records at each age, which is the group trend that the
#' temporal-model predictions report.
#' @param mod A fitted `brmsfit` temporal model.
#' @param data_new
#' Data frame of prediction rows (records by ages) with an `age` column, as
#' returned by `prepare_model_prediction_data()`.
#' @param draw_ids
#' Integer vector of the posterior draws to use, or `NULL` for all draws.
#' @return
#' A numeric matrix with one row per draw and one column per age, sorted by
#' age, with the ages as column names.
#' @examples
#' \dontrun{
#' compute_temporal_model_trend_draws(
#'   mod = mod,
#'   data_new = data_new,
#'   draw_ids = 1:1000
#' )
#' }
compute_temporal_model_trend_draws <- function(
  mod,
  data_new,
  draw_ids = NULL
) {
  assertthat::assert_that(
    inherits(mod, "brmsfit"),
    msg = "`mod` must be a brmsfit object."
  )

  assertthat::assert_that(
    is.data.frame(data_new),
    "age" %in% names(data_new),
    nrow(data_new) > 0L,
    msg = "`data_new` must be a non-empty data frame with an `age` column."
  )

  assertthat::assert_that(
    is.null(draw_ids) || (is.numeric(draw_ids) && !anyNA(draw_ids)),
    msg = "`draw_ids` must be NULL or a numeric vector without NA."
  )

  mat_epred <-
    brms::posterior_epred(
      object = mod,
      newdata = data_new,
      re_formula = NULL,
      allow_new_levels = FALSE,
      draw_ids = draw_ids
    )

  vec_ages <-
    sort(unique(data_new[["age"]]))

  mat_indicator <-
    outer(data_new[["age"]], vec_ages, FUN = "==") * 1

  mat_weights <-
    mat_indicator /
    rep(colSums(mat_indicator), each = nrow(mat_indicator))

  mat_trend <-
    mat_epred %*% mat_weights

  res <-
    base::matrix(
      data = mat_trend,
      nrow = nrow(mat_trend),
      dimnames = list(
        rownames(mat_trend),
        as.character(vec_ages)
      )
    )

  return(res)
}
