compute_weighted_stratum_balance <- function(data_subset) {
  mod <-
    stats::lm(
      zero_balance ~ 0 + base::interaction(region, climatezone) + mem,
      data = data_subset,
      weights = zero_weight
    )

  vec_coef <-
    stats::coef(mod) |>
    tidyr::replace_na(replace = 0)

  data_adjusted <-
    dplyr::mutate(data_subset, mem = 0)

  mat_adjusted <-
    stats::model.matrix(
      ~ 0 + base::interaction(region, climatezone) + mem,
      data = data_adjusted
    )

  vec_pred <-
    base::as.numeric(mat_adjusted %*% vec_coef)

  res <-
    stats::weighted.mean(
      vec_pred,
      dplyr::pull(data_subset, "zero_weight")
    )

  return(res)
}
