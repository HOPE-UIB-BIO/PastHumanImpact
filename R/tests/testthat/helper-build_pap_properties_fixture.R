# Test fixture: non-collinear synthetic PAP columns of one record.
build_pap_properties_fixture <- function(age, shift) {
  res <-
    base::data.frame(
      age = age,
      n0 = 10 + shift + base::seq_along(age),
      n1 = 9 + shift^2 / 3 + base::seq_along(age) * 1.5,
      n2 = 8 + base::sqrt(shift + 1) * 2 + base::seq_along(age)^2,
      n1_minus_n2 = 1 + base::sin(shift) - base::seq_along(age) / 3,
      n2_divided_by_n1 = 0.8 + base::cos(shift) / 5 + base::seq_along(age) / 30,
      n1_divided_by_n0 = 0.9 - base::log(shift + 2) / 4 +
        base::seq_along(age) / 25,
      roc = 0.2 + base::exp(-shift) + base::seq_along(age) / 7,
      dcca_axis_1 = 0.1 + (shift %% 2) / 5 - base::seq_along(age) / 9,
      density_diversity = 0.3 + shift^3 / 80 + base::seq_along(age) / 11,
      stringsAsFactors = FALSE
    )

  return(res)
}
