testthat::test_that("summarise_record_unit_predictor_agreement() counts", {
  data_reference <-
    build_record_units_predictor_fixture(
      dataset_id = c("1", "2", "3"),
      temp = list(c(5, 6), c(7, 8), c(9, 10))
    )

  data_comparison <-
    build_record_units_predictor_fixture(
      dataset_id = c("1", "2", "4"),
      temp = list(c(5, 6.5), c(7, 8), c(1, 2))
    )

  res <-
    summarise_record_unit_predictor_agreement(
      data_reference = data_reference,
      data_comparison = data_comparison,
      value_columns = c("temp", "spd"),
      window_ids = "w1"
    )

  testthat::expect_s3_class(res, "tbl_df")

  testthat::expect_equal(
    base::colnames(res),
    c(
      "variable", "n_record_ages_compared", "n_identical",
      "n_missing_mismatch", "max_abs_difference"
    )
  )

  testthat::expect_equal(dplyr::pull(res, "variable"), c("temp", "spd"))

  # Records 1 and 2 are shared: four record-ages.
  testthat::expect_equal(dplyr::pull(res, "n_record_ages_compared"), c(4L, 4L))

  testthat::expect_equal(dplyr::pull(res, "n_identical"), c(3L, 4L))

  testthat::expect_equal(dplyr::pull(res, "max_abs_difference"), c(0.5, 0))
})

testthat::test_that("summarise_record_unit_predictor_agreement() joins ages", {
  data_reference <-
    build_record_units_predictor_fixture(
      dataset_id = "1",
      temp = list(c(5, 6, 7)),
      age = c(2000, 2500, 3000)
    )

  data_comparison <-
    build_record_units_predictor_fixture(
      dataset_id = "1",
      temp = list(c(5, 6)),
      age = c(2000, 3000)
    )

  res <-
    summarise_record_unit_predictor_agreement(
      data_reference = data_reference,
      data_comparison = data_comparison,
      value_columns = "temp",
      window_ids = "w1"
    )

  # Ages 2000 and 3000 are shared; at 3000 the values are 7 and 6.
  testthat::expect_equal(dplyr::pull(res, "n_record_ages_compared"), 2L)

  testthat::expect_equal(dplyr::pull(res, "n_identical"), 1L)

  testthat::expect_equal(dplyr::pull(res, "max_abs_difference"), 1)
})

testthat::test_that("summarise_record_unit_predictor_agreement() uses window", {
  data_reference <-
    dplyr::bind_rows(
      build_record_units_predictor_fixture(
        dataset_id = "1", temp = list(c(5, 6)), window_id = "w1"
      ),
      build_record_units_predictor_fixture(
        dataset_id = "1", temp = list(c(50, 60)), window_id = "w2"
      )
    )

  res <-
    summarise_record_unit_predictor_agreement(
      data_reference = data_reference,
      data_comparison = data_reference,
      value_columns = "temp",
      window_ids = "w2"
    )

  testthat::expect_equal(dplyr::pull(res, "n_record_ages_compared"), 2L)

  res_all <-
    summarise_record_unit_predictor_agreement(
      data_reference = data_reference,
      data_comparison = data_reference,
      value_columns = "temp"
    )

  testthat::expect_equal(dplyr::pull(res_all, "n_record_ages_compared"), 4L)
})

testthat::test_that("summarise_record_unit_predictor_agreement() handles NA", {
  data_reference <-
    build_record_units_predictor_fixture(
      dataset_id = "1",
      temp = list(c(5, NA, NA))
    )

  data_comparison <-
    build_record_units_predictor_fixture(
      dataset_id = "1",
      temp = list(c(5, 6, NA))
    )

  res <-
    summarise_record_unit_predictor_agreement(
      data_reference = data_reference,
      data_comparison = data_comparison,
      value_columns = "temp"
    )

  # Only the first age has a value in both; the second is missing in one.
  testthat::expect_equal(dplyr::pull(res, "n_record_ages_compared"), 1L)

  testthat::expect_equal(dplyr::pull(res, "n_identical"), 1L)

  testthat::expect_equal(dplyr::pull(res, "n_missing_mismatch"), 1L)
})

testthat::test_that("summarise_record_unit_predictor_agreement() tolerance", {
  data_reference <-
    build_record_units_predictor_fixture(
      dataset_id = "1",
      temp = list(c(5, 6))
    )

  data_comparison <-
    build_record_units_predictor_fixture(
      dataset_id = "1",
      temp = list(c(5, 6 + 1e-10))
    )

  res_exact <-
    summarise_record_unit_predictor_agreement(
      data_reference = data_reference,
      data_comparison = data_comparison,
      value_columns = "temp"
    )

  testthat::expect_equal(dplyr::pull(res_exact, "n_identical"), 1L)

  res_tolerant <-
    summarise_record_unit_predictor_agreement(
      data_reference = data_reference,
      data_comparison = data_comparison,
      value_columns = "temp",
      tolerance = 1e-8
    )

  testthat::expect_equal(dplyr::pull(res_tolerant, "n_identical"), 2L)
})

testthat::test_that("summarise_record_unit_predictor_agreement() no overlap", {
  data_reference <-
    build_record_units_predictor_fixture(
      dataset_id = "1",
      temp = list(c(5, 6))
    )

  data_comparison <-
    build_record_units_predictor_fixture(
      dataset_id = "2",
      temp = list(c(5, 6))
    )

  res <-
    summarise_record_unit_predictor_agreement(
      data_reference = data_reference,
      data_comparison = data_comparison,
      value_columns = "temp"
    )

  testthat::expect_equal(dplyr::pull(res, "n_record_ages_compared"), 0L)

  testthat::expect_equal(dplyr::pull(res, "n_identical"), 0L)

  testthat::expect_true(is.na(dplyr::pull(res, "max_abs_difference")))
})

testthat::test_that("summarise_record_unit_predictor_agreement() validates", {
  data_units <-
    build_record_units_predictor_fixture(
      dataset_id = "1",
      temp = list(c(5, 6))
    )

  testthat::expect_error(
    summarise_record_unit_predictor_agreement(
      data_reference = 1,
      data_comparison = data_units,
      value_columns = "temp"
    ),
    regexp = "Predictor agreement"
  )

  testthat::expect_error(
    summarise_record_unit_predictor_agreement(
      data_reference = data_units,
      data_comparison = data_units,
      value_columns = "missing_column"
    ),
    regexp = "Predictor agreement"
  )

  testthat::expect_error(
    summarise_record_unit_predictor_agreement(
      data_reference = data_units,
      data_comparison = data_units,
      value_columns = "temp",
      tolerance = -1
    ),
    regexp = "Predictor agreement"
  )
})
