#' @title Build a record fixture for the overlap models
#' @description
#' Simulate one record with a demography proxy, a land-use proxy, two
#' climate predictors, and three responses.
#' @param n_rows
#' Integer; number of ages (rows), 500 years apart from 2,000 cal yr BP.
#' @param land_use_mode
#' Character; how land use relates to demography: `"independent"`,
#' `"linear"` (an exact linear function), `"near_linear"`, or `"constant"`.
#' @param with_coordinates
#' Logical; add random `long` and `lat` columns and make `y_3` depend on
#' latitude.
#' @return
#' A tibble with columns `dataset_id`, `age`, `demography`, `land_use`,
#' `clim_a`, `clim_b`, `y_1`, `y_2`, `y_3`, and optionally `long` and `lat`.
#' @examples
#' \dontrun{
#' build_human_overlap_fixture(land_use_mode = "linear")
#' }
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

  data_record <-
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

  res <-
    if (
      base::isTRUE(with_coordinates)
    ) {
      data_record |>
        dplyr::mutate(
          long = stats::runif(n_rows, min = -10, max = 30),
          lat = stats::runif(n_rows, min = 40, max = 60),
          y_3 = .data[["lat"]] / 10 + stats::rnorm(n_rows, sd = 0.3)
        )
    } else {
      data_record
    }

  return(res)
}
