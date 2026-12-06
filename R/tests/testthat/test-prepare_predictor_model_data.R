testthat::test_that("prepare_predictor_model_data() prepares long model data", {
  data_predictors <-
    tibble::tibble(
      dataset_id = c("d1", "d2"),
      data_merge = list(
        tibble::tibble(
          age = c(0, 500),
          temp_annual = c(1, 2)
        ),
        tibble::tibble(
          age = c(0, 500),
          temp_annual = c(3, 4)
        )
      )
    )

  data_meta <-
    tibble::tibble(
      dataset_id = c("d1", "d2"),
      region = c("Europe", "Europe"),
      data_publicity = c("public", "public")
    )

  data_regions <-
    tibble::tibble(
      dataset_id = c("d1", "d2"),
      region = c("Europe", "Europe")
    )

  data_climatezones <-
    tibble::tibble(
      dataset_id = c("d1", "d2"),
      climatezone = c("Temperate", "Temperate")
    )

  result <-
    prepare_predictor_model_data(
      data_predictors = data_predictors,
      data_meta = data_meta,
      data_regions = data_regions,
      data_climatezones = data_climatezones,
      age_from = 0,
      age_to = 500,
      min_records = 2
    )

  data_model <- result[["data_model"]]

  testthat::expect_true(is.list(result))
  testthat::expect_s3_class(data_model, "data.frame")
  testthat::expect_setequal(unique(data_model[["analysis"]]), "predictor_temporal")
  testthat::expect_setequal(unique(data_model[["variable"]]), "temp_annual")
  testthat::expect_true(all(data_model[["n_records"]] == 2))
})

testthat::test_that("prepare_predictor_model_data() returns constants separately", {
  data_predictors <-
    tibble::tibble(
      dataset_id = c("d1", "d2"),
      data_merge = list(
        tibble::tibble(age = c(0, 500), temp_annual = c(1, 1)),
        tibble::tibble(age = c(0, 500), temp_annual = c(1, 1))
      )
    )

  data_meta <-
    tibble::tibble(
      dataset_id = c("d1", "d2"),
      region = c("Europe", "Europe"),
      data_publicity = c("public", "public")
    )

  data_regions <-
    tibble::tibble(
      dataset_id = c("d1", "d2"),
      region = c("Europe", "Europe")
    )

  data_climatezones <-
    tibble::tibble(
      dataset_id = c("d1", "d2"),
      climatezone = c("Temperate", "Temperate")
    )

  result <-
    prepare_predictor_model_data(
      data_predictors = data_predictors,
      data_meta = data_meta,
      data_regions = data_regions,
      data_climatezones = data_climatezones,
      age_from = 0,
      age_to = 500,
      min_records = 2
    )

  testthat::expect_true(nrow(result[["data_model"]]) > 0)
  testthat::expect_true(nrow(result[["data_constant"]]) > 0)
})

testthat::test_that("prepare_predictor_model_data() adds human-proxy rows", {
  data_predictors <-
    tibble::tibble(
      dataset_id = c("d1", "d2", "d3"),
      data_merge = base::list(
        tibble::tibble(age = c(0, 500, 1000), temp_annual = c(1, 2, 3)),
        tibble::tibble(age = c(0, 500, 1000), temp_annual = c(3, 4, 5)),
        tibble::tibble(age = c(0, 500, 1000), temp_annual = c(5, 6, 7))
      )
    )

  data_meta <-
    tibble::tibble(
      dataset_id = c("d1", "d2", "d3"),
      region = c("Europe", "Europe", "Latin America"),
      data_publicity = c("public", "public", "private")
    )

  data_regions <-
    tibble::tibble(
      dataset_id = c("d1", "d2", "d3"),
      region = c("Europe", "Europe", "Latin America")
    )

  data_climatezones <-
    tibble::tibble(
      dataset_id = c("d1", "d2", "d3"),
      climatezone = c("Temperate", "Temperate", "Tropical")
    )

  data_human_proxies <-
    tidyr::expand_grid(
      dataset_id = c("d1", "d2", "d3", "d4"),
      age = c(500, 1000, 1500),
      variable = c("kk10", "hyde_3_5_land_use")
    ) |>
    dplyr::mutate(
      value = base::seq_len(dplyr::n()) / 100
    )

  result_without <-
    prepare_predictor_model_data(
      data_predictors = data_predictors,
      data_meta = data_meta,
      data_regions = data_regions,
      data_climatezones = data_climatezones,
      age_from = 0,
      age_to = 1000,
      min_records = 2
    )

  result <-
    prepare_predictor_model_data(
      data_predictors = data_predictors,
      data_meta = data_meta,
      data_regions = data_regions,
      data_climatezones = data_climatezones,
      age_from = 0,
      age_to = 1000,
      min_records = 2,
      data_human_proxies = data_human_proxies
    )

  data_model <-
    result[["data_model"]]

  data_human <-
    data_model |>
    dplyr::filter(.data[["variable"]] != "temp_annual")

  testthat::expect_identical(
    data_model |>
      dplyr::filter(.data[["variable"]] == "temp_annual"),
    result_without[["data_model"]]
  )
  testthat::expect_setequal(
    base::unique(dplyr::pull(data_human, "variable")),
    c("kk10", "hyde_3_5_land_use")
  )
  testthat::expect_setequal(
    base::as.character(dplyr::pull(data_human, "dataset_id")),
    c("d1", "d2")
  )
  testthat::expect_setequal(dplyr::pull(data_human, "age"), c(500, 1000))
  testthat::expect_true(
    base::all(dplyr::pull(data_human, "analysis") == "predictor_temporal")
  )
  testthat::expect_identical(base::nrow(data_human), 8L)
})

testthat::test_that("prepare_predictor_model_data() validates human proxies", {
  data_predictors <-
    tibble::tibble(
      dataset_id = "d1",
      data_merge = base::list(tibble::tibble(age = 0, temp_annual = 1))
    )

  data_meta <-
    tibble::tibble(
      dataset_id = "d1",
      region = "Europe",
      data_publicity = "public"
    )

  testthat::expect_error(
    prepare_predictor_model_data(
      data_predictors = data_predictors,
      data_meta = data_meta,
      data_regions = tibble::tibble(dataset_id = "d1", region = "Europe"),
      data_climatezones = tibble::tibble(dataset_id = "d1", climatezone = "T"),
      min_records = 1,
      data_human_proxies = tibble::tibble(dataset_id = "d1", age = 0)
    ),
    regexp = "data_human_proxies"
  )
})
