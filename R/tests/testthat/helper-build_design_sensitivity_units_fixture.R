build_design_sensitivity_units_fixture <- function() {
  set.seed(900723)

  res <-
    tibble::tibble(
      window_id = c("common", "native"),
      dataset_id = c("1", "1"),
      n_samples = c(4L, 3L),
      data_merge = list(
        tibble::tibble(
          age = c(2000, 2500, 3000, 3500),
          temp = stats::rnorm(4),
          prec = stats::rnorm(4),
          kk10 = c(0, 0.2, 0.1, 0.2)
        ),
        tibble::tibble(
          age = c(2500, 3500, 4500),
          temp = stats::rnorm(3),
          prec = stats::rnorm(3),
          kk10 = c(0.3, 0.1, NA)
        )
      )
    )

  return(res)
}
