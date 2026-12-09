build_human_overlap_fixture <- function(
  n_rows = 13L,
  land_use_mode = "independent",
  with_coordinates = FALSE
) {
  vec_age <-
    base::seq(from = 2000, by = 500, length.out = n_rows)

  vec_demography <-
    base::seq_len(n_rows) / n_rows + stats::rnorm(n_rows, sd = 0.3)

  vec_land_use <-
    base::switch(
      land_use_mode,
      independent = stats::rnorm(n_rows),
      linear = 2 * vec_demography + 1,
      near_linear = 2 * vec_demography + 1 + stats::rnorm(n_rows, sd = 1e-4),
      constant = base::rep(0.5, n_rows)
    )

  vec_clim_a <-
    stats::rnorm(n_rows)

  vec_clim_b <-
    stats::rnorm(n_rows)

  res <-
    tibble::tibble(
      dataset_id = base::as.character(base::seq_len(n_rows)),
      age = vec_age,
      demography = vec_demography,
      land_use = vec_land_use,
      clim_a = vec_clim_a,
      clim_b = vec_clim_b,
      y_1 = vec_demography + vec_clim_a + stats::rnorm(n_rows, sd = 0.5),
      y_2 = vec_land_use - vec_clim_b + stats::rnorm(n_rows, sd = 0.5),
      y_3 = stats::rnorm(n_rows)
    )

  if (
    base::isTRUE(with_coordinates)
  ) {
    res <-
      res |>
      dplyr::mutate(
        long = stats::runif(n_rows, min = -10, max = 30),
        lat = stats::runif(n_rows, min = 40, max = 60),
        y_3 = .data[["lat"]] / 10 + stats::rnorm(n_rows, sd = 0.3)
      )
  }

  return(res)
}
