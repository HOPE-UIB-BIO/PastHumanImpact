testthat::test_that("prepare_h2_climate_units() builds one unit per window", {
  vec_climate <-
    c("temp_annual", "temp_cold")

  data_predictors <-
    tidyr::expand_grid(
      region = "Europe",
      climatezone = c("Polar", "Arid"),
      variable = c(vec_climate, "kk10"),
      age = c(500, 1000, 2000, 2500)
    ) |>
    dplyr::mutate(value = base::seq_len(dplyr::n()))

  ages_main <-
    c("2000", "2500")

  ages_native <-
    c("500", "1000", "2000", "2500")

  list_m2 <-
    base::list(
      common_cohort = tibble::tibble(
        region = "Europe",
        climatezone = c("Polar", "Arid"),
        m2 = base::rep(
          base::list(base::matrix(
            0,
            nrow = 2,
            ncol = 2,
            dimnames = base::list(ages_main, ages_main)
          )),
          2
        )
      ),
      native = tibble::tibble(
        region = "Europe",
        climatezone = "Polar",
        m2 = base::list(
          base::matrix(
            0,
            nrow = 4,
            ncol = 4,
            dimnames = base::list(ages_native, ages_native)
          )
        )
      )
    )

  data_windows <-
    tibble::tibble(
      profile_id = c("a", "b", "c"),
      human_proxy = c("kk10", "spd", "kk10"),
      age_window = c("common_cohort", "common_cohort", "native"),
      age_from = c(2000, 2000, 500),
      age_to = c(2500, 2500, 1000),
      window_id = c("2000_2500", "2000_2500", "500_1000")
    )

  res <-
    prepare_h2_climate_units(
      data_predictors = data_predictors,
      list_m2 = list_m2,
      data_windows = data_windows,
      climate_predictors = vec_climate
    )

  data_native <-
    res |>
    dplyr::filter(.data[["window_id"]] == "500_1000")

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c(
      "age_window", "window_id", "region", "climatezone", "data_merge",
      "m2", "n_ages"
    )
  )
  testthat::expect_identical(base::nrow(res), 3L)
  testthat::expect_identical(dplyr::pull(data_native, "n_ages"), 2L)
  testthat::expect_named(
    purrr::pluck(data_native, "data_merge", 1),
    c("age", vec_climate)
  )
  testthat::expect_identical(
    base::colnames(purrr::pluck(data_native, "m2", 1)),
    c("500", "1000")
  )
})

testthat::test_that("prepare_h2_climate_units() validates inputs", {
  testthat::expect_error(
    prepare_h2_climate_units(
      data_predictors = tibble::tibble(),
      list_m2 = base::list(),
      data_windows = tibble::tibble(age_window = "native")
    ),
    regexp = "data_windows"
  )
  testthat::expect_error(
    prepare_h2_climate_units(
      data_predictors = tibble::tibble(),
      list_m2 = base::list(common_cohort = tibble::tibble()),
      data_windows = tibble::tibble(
        age_window = "native", window_id = "w", age_from = 1, age_to = 2
      )
    ),
    regexp = "list_m2"
  )
})
