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
