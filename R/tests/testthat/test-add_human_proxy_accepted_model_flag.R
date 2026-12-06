testthat::test_that("add_human_proxy_accepted_model_flag() flags used models", {
  data_status <-
    tibble::tibble(
      profile_id = c("spd_native", "kk10_native", "hyde_native", "spd_native"),
      human_predictor = c("sqrt_spd", "kk10", "hyde", "sqrt_spd"),
      region = c("Asia", "Asia", "Asia", "Europe"),
      climatezone = "Arid"
    )
  data_accepted <-
    tibble::tibble(
      variable = c("kk10", "temp_annual", "hyde"),
      region = c("Asia", "Europe", "Oceania"),
      climatezone = "Arid"
    )

  res <-
    add_human_proxy_accepted_model_flag(
      data_status = data_status,
      data_accepted_models = data_accepted,
      climate_predictors = c("temp_annual", "prec_summer")
    )

  testthat::expect_identical(
    dplyr::select(res, -dplyr::all_of("has_accepted_predictor_model")),
    data_status
  )
  testthat::expect_identical(
    dplyr::pull(res, "has_accepted_predictor_model"),
    c(FALSE, TRUE, FALSE, TRUE)
  )
})

testthat::test_that("add_human_proxy_accepted_model_flag() handles no models", {
  data_status <-
    tibble::tibble(
      profile_id = "spd_native",
      human_predictor = "sqrt_spd",
      region = "Asia",
      climatezone = "Arid"
    )

  res <-
    add_human_proxy_accepted_model_flag(
      data_status = data_status,
      data_accepted_models = tibble::tibble(
        variable = character(0),
        region = character(0),
        climatezone = character(0)
      ),
      climate_predictors = "temp_annual"
    )

  testthat::expect_false(dplyr::pull(res, "has_accepted_predictor_model"))
})

testthat::test_that("add_human_proxy_accepted_model_flag() validates input", {
  data_status <-
    tibble::tibble(
      human_predictor = "sqrt_spd",
      region = "Asia",
      climatezone = "Arid"
    )

  testthat::expect_error(
    add_human_proxy_accepted_model_flag(
      data_status = dplyr::select(data_status, -"human_predictor"),
      data_accepted_models = tibble::tibble(
        variable = "kk10", region = "Asia", climatezone = "Arid"
      ),
      climate_predictors = "temp_annual"
    ),
    regexp = "`data_status` must contain"
  )
  testthat::expect_error(
    add_human_proxy_accepted_model_flag(
      data_status = data_status,
      data_accepted_models = tibble::tibble(variable = "kk10"),
      climate_predictors = "temp_annual"
    ),
    regexp = "`data_accepted_models` must contain"
  )
  testthat::expect_error(
    add_human_proxy_accepted_model_flag(
      data_status = data_status,
      data_accepted_models = tibble::tibble(
        variable = "kk10", region = "Asia", climatezone = "Arid"
      ),
      climate_predictors = NA_character_
    ),
    regexp = "`climate_predictors` must be"
  )
})
