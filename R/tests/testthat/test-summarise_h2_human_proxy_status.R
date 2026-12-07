testthat::test_that("summarise_h2_human_proxy_status() flags estimable", {
  data_fits <-
    tibble::tibble(
      profile_id = "h2_kk10_native",
      human_proxy = "kk10",
      human_predictor = "kk10",
      age_window = "native",
      window_id = "500_8000",
      region = "Europe",
      climatezone = c("Polar", "Arid", "Cold"),
      n_ages = 10L,
      climate_set = "temp_annual",
      is_constant_observed_proxy = FALSE,
      is_estimable_design = c(TRUE, TRUE, FALSE),
      design_exclusion_reason = c(NA, NA, "no climate predictor"),
      fit_error = NA_character_,
      varhp = base::list(NULL, NULL, NULL)
    )

  data_importance <-
    tibble::tibble(
      profile_id = "h2_kk10_native",
      region = "Europe",
      climatezone = c("Polar", "Polar", "Arid", "Arid"),
      predictor = c("human", "climate", "human", "climate"),
      is_importance_eligible = c(TRUE, TRUE, FALSE, FALSE)
    )

  data_accepted_models <-
    tibble::tibble(
      model_id = "m1",
      variable = "kk10",
      region = "Europe",
      climatezone = "Arid"
    )

  res <-
    summarise_h2_human_proxy_status(
      data_fits = data_fits,
      data_importance = data_importance,
      data_accepted_models = data_accepted_models,
      climate_predictors = c("temp_annual", "temp_cold")
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c(
      "profile_id", "human_proxy", "human_predictor", "age_window",
      "window_id", "region", "climatezone", "n_ages", "climate_set",
      "is_constant_observed_proxy", "is_estimable_design",
      "design_exclusion_reason", "fit_error", "is_importance_eligible",
      "is_estimable", "has_accepted_predictor_model"
    )
  )
  testthat::expect_identical(
    dplyr::pull(res, "climatezone"),
    c("Arid", "Cold", "Polar")
  )
  testthat::expect_identical(
    dplyr::pull(res, "is_estimable"),
    c(FALSE, FALSE, TRUE)
  )
  testthat::expect_identical(
    dplyr::pull(res, "has_accepted_predictor_model"),
    c(TRUE, FALSE, FALSE)
  )
})

testthat::test_that("summarise_h2_human_proxy_status() validates input", {
  testthat::expect_error(
    summarise_h2_human_proxy_status(
      data_fits = tibble::tibble(profile_id = "a"),
      data_importance = tibble::tibble(),
      data_accepted_models = tibble::tibble(),
      climate_predictors = "temp_annual"
    ),
    regexp = "data_fits"
  )
})
