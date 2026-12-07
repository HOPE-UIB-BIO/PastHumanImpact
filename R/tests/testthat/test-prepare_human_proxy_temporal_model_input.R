testthat::test_that("prepare_human_proxy_temporal_model_input() selects", {
  data_values <-
    tidyr::expand_grid(
      dataset_id = c("d1", "d2"),
      age_bp = c(2000, 2500),
      proxy = c("spd", "kk10", "hyde_3_5_land_use", "hyde_3_5_population"),
      support = c("spd_buffer", "radius_50km")
    ) |>
    dplyr::mutate(
      value = base::seq_len(dplyr::n()) / 100,
      value_transformed = dplyr::if_else(
        .data[["proxy"]] == "spd",
        base::sqrt(.data[["value"]]),
        .data[["value"]]
      )
    )

  res <-
    prepare_human_proxy_temporal_model_input(
      data_values = data_values
    )

  data_expected_spd <-
    data_values |>
    dplyr::filter(
      .data[["proxy"]] == "spd",
      .data[["support"]] == "spd_buffer"
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(res, c("dataset_id", "age", "variable", "value"))
  testthat::expect_setequal(
    base::unique(dplyr::pull(res, "variable")),
    c("sqrt_spd", "kk10", "hyde_3_5_land_use")
  )
  testthat::expect_identical(base::nrow(res), 12L)
  testthat::expect_equal(
    res |>
      dplyr::filter(.data[["variable"]] == "sqrt_spd") |>
      dplyr::arrange(.data[["dataset_id"]], .data[["age"]]) |>
      dplyr::pull("value"),
    data_expected_spd |>
      dplyr::arrange(.data[["dataset_id"]], .data[["age_bp"]]) |>
      dplyr::pull("value_transformed"),
    tolerance = 1e-8
  )
})

testthat::test_that("prepare_human_proxy_temporal_model_input() drops rows", {
  data_values <-
    tidyr::expand_grid(
      dataset_id = c("d1", "d2"),
      age_bp = c(2000, 2500),
      proxy = c("spd", "kk10"),
      support = "spd_buffer"
    ) |>
    dplyr::mutate(
      value = c(0, 0, 0.1, 0.2, 0.3, NA, 0.5, 0.6),
      value_transformed = .data[["value"]]
    )

  res <-
    prepare_human_proxy_temporal_model_input(
      data_values = data_values,
      data_spd_unavailable = tibble::tibble(dataset_id = "d1"),
      proxy_variables = c(sqrt_spd = "spd", kk10 = "kk10")
    )

  testthat::expect_identical(
    res |>
      dplyr::filter(.data[["variable"]] == "sqrt_spd") |>
      dplyr::pull("dataset_id") |>
      base::unique(),
    "d2"
  )
  testthat::expect_identical(
    res |>
      dplyr::filter(.data[["variable"]] == "kk10") |>
      base::nrow(),
    3L
  )
  testthat::expect_false(base::anyNA(dplyr::pull(res, "value")))
})

testthat::test_that("prepare_human_proxy_temporal_model_input() validates", {
  testthat::expect_error(
    prepare_human_proxy_temporal_model_input(
      data_values = tibble::tibble(dataset_id = "d1")
    ),
    regexp = "data_values"
  )
  testthat::expect_error(
    prepare_human_proxy_temporal_model_input(
      data_values = tibble::tibble(
        dataset_id = "d1", age_bp = 1, proxy = "spd", support = "s",
        value = 1, value_transformed = 1
      ),
      proxy_variables = c("spd")
    ),
    regexp = "proxy_variables"
  )
  testthat::expect_error(
    prepare_human_proxy_temporal_model_input(
      data_values = tibble::tibble(
        dataset_id = "d1", age_bp = 1, proxy = "spd", support = "s",
        value = 1, value_transformed = 1
      ),
      data_spd_unavailable = tibble::tibble(record = "d1")
    ),
    regexp = "data_spd_unavailable"
  )
})

testthat::test_that("prepare_human_proxy_temporal_model_input() edge cases", {
  data_values <-
    tibble::tibble(
      dataset_id = "d1",
      age_bp = 2000,
      proxy = "kk10",
      support = "radius_50km",
      value = 0.1,
      value_transformed = 0.1
    )

  res <-
    prepare_human_proxy_temporal_model_input(data_values = data_values)

  testthat::expect_identical(base::nrow(res), 0L)
  testthat::expect_named(res, c("dataset_id", "age", "variable", "value"))
})

testthat::test_that("prepare_human_proxy_temporal_model_input() stops at 1", {
  data_values <-
    tibble::tibble(
      dataset_id = "d1",
      age_bp = c(2000, 2500),
      proxy = "kk10",
      support = "spd_buffer",
      value = c(0.5, 1),
      value_transformed = c(0.5, 1)
    )

  testthat::expect_error(
    prepare_human_proxy_temporal_model_input(data_values = data_values),
    regexp = "below 1"
  )

  res <-
    prepare_human_proxy_temporal_model_input(
      data_values = data_values,
      fraction_variables = character(0)
    )

  testthat::expect_identical(dplyr::pull(res, "value"), c(0.5, 1))
})
