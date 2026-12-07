testthat::test_that("prepare_h2_human_proxy_observed() keeps proxy values", {
  data_temporal_model <-
    tibble::tibble(
      dataset_id = c(1L, 1L, 2L, 2L),
      region = "Europe",
      climatezone = "Polar",
      variable = c("sqrt_spd", "temp_annual", "kk10", "hyde_3_5_land_use"),
      age = c(500, 500, 1000, 1500),
      value = c(0.2, 5, 0.3, 0)
    )

  res <-
    prepare_h2_human_proxy_observed(
      data_temporal_model = data_temporal_model,
      proxy_predictors = c(
        spd = "sqrt_spd",
        kk10 = "kk10",
        hyde_3_5_land_use = "hyde_3_5_land_use"
      ),
      support = "spd_buffer"
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c(
      "dataset_id", "region", "climatezone", "proxy", "support", "age_bp",
      "value_transformed"
    )
  )
  testthat::expect_identical(
    dplyr::pull(res, "proxy"),
    c("spd", "kk10", "hyde_3_5_land_use")
  )
  testthat::expect_identical(dplyr::pull(res, "dataset_id"), c("1", "2", "2"))
  testthat::expect_identical(
    dplyr::pull(res, "age_bp"),
    c(500, 1000, 1500)
  )
  testthat::expect_true(
    base::all(dplyr::pull(res, "support") == "spd_buffer")
  )
})

testthat::test_that("prepare_h2_human_proxy_observed() validates input", {
  testthat::expect_error(
    prepare_h2_human_proxy_observed(
      data_temporal_model = tibble::tibble(dataset_id = 1L),
      proxy_predictors = c(spd = "sqrt_spd"),
      support = "spd_buffer"
    ),
    regexp = "data_temporal_model"
  )

  testthat::expect_error(
    prepare_h2_human_proxy_observed(
      data_temporal_model = tibble::tibble(
        dataset_id = 1L,
        region = "Europe",
        climatezone = "Polar",
        variable = "sqrt_spd",
        age = 500,
        value = 0.2
      ),
      proxy_predictors = "sqrt_spd",
      support = "spd_buffer"
    ),
    regexp = "proxy_predictors"
  )
})
