build_h2_run_fixture <- function() {
  vec_climate <-
    c("temp_annual", "temp_cold")

  vec_groups <-
    c("Polar", "Arid", "Tropical", "Cold")

  data_predictors <-
    tidyr::expand_grid(
      region = "Europe",
      climatezone = vec_groups,
      variable = c(vec_climate, "kk10"),
      age = c(2000, 2500, 3000)
    ) |>
    dplyr::mutate(value = base::seq_len(dplyr::n()) / 7) |>
    dplyr::filter(
      !(.data[["climatezone"]] == "Tropical" &
        .data[["variable"]] == "kk10" & .data[["age"]] == 3000),
      !(.data[["climatezone"]] == "Cold" & .data[["variable"]] == "kk10")
    )

  ages <-
    c("2000", "2500", "3000")

  data_m2 <-
    tibble::tibble(
      region = "Europe",
      climatezone = vec_groups,
      m2 = base::rep(
        base::list(base::matrix(
          0,
          nrow = 3,
          ncol = 3,
          dimnames = base::list(ages, ages)
        )),
        4
      )
    )

  data_window <-
    tibble::tibble(
      profile_id = "h2_kk10_common_cohort",
      human_proxy = "kk10",
      human_predictor = "kk10",
      age_window = "common_cohort",
      age_from = 2000,
      age_to = 3000,
      window_id = "2000_3000"
    )

  data_units <-
    prepare_h2_climate_units(
      data_predictors = data_predictors,
      list_m2 = base::list(common_cohort = data_m2),
      data_windows = data_window,
      climate_predictors = vec_climate
    )

  data_climate <-
    tibble::tibble(
      age_window = "common_cohort",
      window_id = "2000_3000",
      region = "Europe",
      climatezone = vec_groups,
      climate_predictors = base::list(
        "temp_annual", "temp_annual", "temp_annual", "temp_annual"
      ),
      climate_set = "temp_annual"
    )

  data_variation <-
    tibble::tibble(
      human_proxy = "kk10",
      window_id = "2000_3000",
      region = "Europe",
      climatezone = vec_groups,
      n_records = 3L,
      n_values = 9L,
      n_distinct_values = c(9L, 1L, 9L, 9L),
      is_constant = c(FALSE, TRUE, FALSE, FALSE)
    )

  res <-
    base::list(
      data_predictors = data_predictors,
      data_m2 = data_m2,
      data_window = data_window,
      data_units = data_units,
      data_climate = data_climate,
      data_variation = data_variation
    )

  return(res)
}

testthat::test_that("prepare_h2_human_proxy_run() flags estimable groups", {
  list_fixture <-
    build_h2_run_fixture()

  res <-
    prepare_h2_human_proxy_run(
      data_predictors = list_fixture[["data_predictors"]],
      data_m2 = list_fixture[["data_m2"]],
      data_window = list_fixture[["data_window"]],
      data_units = list_fixture[["data_units"]],
      data_climate = list_fixture[["data_climate"]],
      data_variation = list_fixture[["data_variation"]]
    ) |>
    dplyr::arrange(.data[["climatezone"]])

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_true(
    base::all(
      c(
        "profile_id", "human_proxy", "human_predictor", "age_window",
        "window_id", "region", "climatezone", "data_merge", "m2",
        "climate_predictors", "climate_set", "n_ages",
        "is_estimable_design", "design_exclusion_reason"
      ) %in% base::names(res)
    )
  )
  testthat::expect_identical(
    dplyr::pull(res, "climatezone"),
    c("Arid", "Cold", "Polar", "Tropical")
  )
  testthat::expect_identical(
    dplyr::pull(res, "is_estimable_design"),
    c(FALSE, FALSE, TRUE, FALSE)
  )
  testthat::expect_identical(
    dplyr::pull(res, "design_exclusion_reason"),
    c(
      "constant_observed_proxy",
      "no_human_predictor",
      NA_character_,
      "human_predictor_ages_differ"
    )
  )
  testthat::expect_named(
    purrr::pluck(res, "data_merge", 3),
    c("age", "temp_annual", "kk10")
  )
})

testthat::test_that("prepare_h2_human_proxy_run() flags empty climate sets", {
  list_fixture <-
    build_h2_run_fixture()

  data_climate <-
    list_fixture[["data_climate"]] |>
    dplyr::mutate(
      climate_predictors = base::list(
        character(0), "temp_annual", "temp_annual", "temp_annual"
      )
    )

  res <-
    prepare_h2_human_proxy_run(
      data_predictors = list_fixture[["data_predictors"]],
      data_m2 = list_fixture[["data_m2"]],
      data_window = list_fixture[["data_window"]],
      data_units = list_fixture[["data_units"]],
      data_climate = data_climate,
      data_variation = list_fixture[["data_variation"]]
    ) |>
    dplyr::filter(.data[["climatezone"]] == "Polar")

  testthat::expect_false(dplyr::pull(res, "is_estimable_design"))
  testthat::expect_identical(
    dplyr::pull(res, "design_exclusion_reason"),
    "no_climate_predictor"
  )
})

testthat::test_that("prepare_h2_human_proxy_run() validates inputs", {
  list_fixture <-
    build_h2_run_fixture()

  testthat::expect_error(
    prepare_h2_human_proxy_run(
      data_predictors = list_fixture[["data_predictors"]],
      data_m2 = list_fixture[["data_m2"]],
      data_window = dplyr::bind_rows(
        list_fixture[["data_window"]],
        list_fixture[["data_window"]]
      ),
      data_units = list_fixture[["data_units"]],
      data_climate = list_fixture[["data_climate"]],
      data_variation = list_fixture[["data_variation"]]
    ),
    regexp = "data_window"
  )
  testthat::expect_error(
    prepare_h2_human_proxy_run(
      data_predictors = list_fixture[["data_predictors"]],
      data_m2 = list_fixture[["data_m2"]],
      data_window = list_fixture[["data_window"]],
      data_units = list_fixture[["data_units"]],
      data_climate = tibble::tibble(region = "Europe"),
      data_variation = list_fixture[["data_variation"]]
    ),
    regexp = "data_climate"
  )
})
