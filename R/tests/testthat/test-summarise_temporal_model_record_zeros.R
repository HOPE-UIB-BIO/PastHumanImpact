testthat::test_that("summarise_temporal_model_record_zeros() counts zeros", {
  data_observed <-
    tibble::tibble(
      dataset_id = base::rep(c("a", "b", "c"), each = 3),
      age = base::rep(c(1000, 3000, 9000), times = 3),
      value = c(0, 0, 0, 0, 0.2, 0.4, 0, 0.2, 0.2)
    )

  res <-
    summarise_temporal_model_record_zeros(
      data_observed = data_observed,
      y_var = "value",
      group_var = "dataset_id",
      common_window = c(2000, 8000),
      native_window = c(500, 8500)
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c(
      "n_records", "n_all_zero_records", "share_zero_values",
      "n_distinct_common", "n_distinct_native"
    )
  )
  testthat::expect_identical(dplyr::pull(res, "n_records"), 3L)
  testthat::expect_identical(dplyr::pull(res, "n_all_zero_records"), 1L)
  testthat::expect_equal(dplyr::pull(res, "share_zero_values"), 5 / 9)
  testthat::expect_identical(dplyr::pull(res, "n_distinct_common"), 2L)
  testthat::expect_identical(dplyr::pull(res, "n_distinct_native"), 2L)
})

testthat::test_that("summarise_temporal_model_record_zeros() validates", {
  testthat::expect_error(
    summarise_temporal_model_record_zeros(
      data_observed = tibble::tibble(dataset_id = "a", age = 1),
      y_var = "value",
      group_var = "dataset_id",
      common_window = c(2000, 8000),
      native_window = c(500, 8500)
    ),
    regexp = "data_observed"
  )

  testthat::expect_error(
    summarise_temporal_model_record_zeros(
      data_observed = tibble::tibble(dataset_id = "a", age = 1, value = 0),
      y_var = "value",
      group_var = "dataset_id",
      common_window = 2000,
      native_window = c(500, 8500)
    ),
    regexp = "window"
  )
})
