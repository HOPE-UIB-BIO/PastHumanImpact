testthat::test_that("compute_human_proxy_log_offsets() halves minimum", {
  data_units <-
    tibble::tibble(
      unit_id = c("a", "b"),
      data_merge = list(
        tibble::tibble(x = c(0, 0.4, NA), y = c(2, 3, 4)),
        tibble::tibble(x = c(0.2, 1), y = c(0, 8))
      )
    )

  res <-
    compute_human_proxy_log_offsets(
      data_units = data_units,
      human_columns = c("y", "x")
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c("column", "min_positive", "offset_fraction", "offset")
  )
  testthat::expect_equal(dplyr::pull(res, "column"), c("y", "x"))
  testthat::expect_equal(dplyr::pull(res, "min_positive"), c(2, 0.2))
  testthat::expect_equal(dplyr::pull(res, "offset"), c(1, 0.1))
})

testthat::test_that("compute_human_proxy_log_offsets() uses the fraction", {
  data_units <-
    tibble::tibble(data_merge = list(tibble::tibble(x = c(0, 4))))

  res <-
    compute_human_proxy_log_offsets(
      data_units = data_units,
      human_columns = "x",
      offset_fraction = 0.25
    )

  testthat::expect_equal(dplyr::pull(res, "offset"), 1)
  testthat::expect_equal(dplyr::pull(res, "offset_fraction"), 0.25)
})

testthat::test_that("compute_human_proxy_log_offsets() rejects bad values", {
  data_negative <-
    tibble::tibble(data_merge = list(tibble::tibble(x = c(-1, 4))))

  data_zero <-
    tibble::tibble(data_merge = list(tibble::tibble(x = c(0, NA))))

  testthat::expect_error(
    compute_human_proxy_log_offsets(data_negative, "x"),
    regexp = "negative"
  )

  testthat::expect_error(
    compute_human_proxy_log_offsets(data_zero, "x"),
    regexp = "positive"
  )
})

testthat::test_that("compute_human_proxy_log_offsets() validates inputs", {
  data_units <-
    tibble::tibble(data_merge = list(tibble::tibble(x = 1)))

  testthat::expect_error(
    compute_human_proxy_log_offsets(data_units, "missing"),
    regexp = "Log-offset inputs"
  )

  testthat::expect_error(
    compute_human_proxy_log_offsets(data_units, "x", offset_fraction = 0),
    regexp = "Log-offset inputs"
  )

  testthat::expect_error(
    compute_human_proxy_log_offsets(data_units, "x", data_col = "other"),
    regexp = "Log-offset inputs"
  )
})
