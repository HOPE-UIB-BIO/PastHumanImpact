testthat::test_that("prepare_human_proxy_transformed_columns() ranks", {
  data_source <-
    tibble::tibble(
      age = c(1, 2, 3, 4),
      x = c(0.5, NA, 0.1, 0.5),
      y = c(10, 20, 30, 40)
    )

  res <-
    prepare_human_proxy_transformed_columns(
      data_source = data_source,
      human_columns = "x",
      transformation = "rank"
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(res, c("age", "x", "y"))
  testthat::expect_equal(dplyr::pull(res, "x"), c(2.5, NA, 1, 2.5))
  testthat::expect_equal(dplyr::pull(res, "y"), c(10, 20, 30, 40))
})

testthat::test_that("prepare_human_proxy_transformed_columns() logs", {
  data_source <-
    tibble::tibble(x = c(0, 1, NA), z = c(0, 2, 3))

  data_offsets <-
    tibble::tibble(column = c("z", "x"), offset = c(1, 0.5))

  res <-
    prepare_human_proxy_transformed_columns(
      data_source = data_source,
      human_columns = c("x", "z"),
      transformation = "log_offset",
      log_offsets = data_offsets
    )

  testthat::expect_equal(
    dplyr::pull(res, "x"),
    c(base::log(0.5), base::log(1.5), NA),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    dplyr::pull(res, "z"),
    base::log(c(1, 3, 4)),
    tolerance = 1e-8
  )
})

testthat::test_that("prepare_human_proxy_transformed_columns() edge cases", {
  data_empty <-
    tibble::tibble(x = base::numeric())

  res_empty <-
    prepare_human_proxy_transformed_columns(
      data_source = data_empty,
      human_columns = "x",
      transformation = "rank"
    )

  testthat::expect_equal(base::nrow(res_empty), 0L)

  data_bad <-
    tibble::tibble(x = c(-2, 1))

  testthat::expect_error(
    prepare_human_proxy_transformed_columns(
      data_source = data_bad,
      human_columns = "x",
      transformation = "log_offset",
      log_offsets = tibble::tibble(column = "x", offset = 1)
    ),
    regexp = "not positive"
  )
})

testthat::test_that("prepare_human_proxy_transformed_columns() validates", {
  data_source <-
    tibble::tibble(x = c(1, 2))

  testthat::expect_error(
    prepare_human_proxy_transformed_columns(data_source, "y", "rank"),
    regexp = "Proxy-transformation inputs"
  )

  testthat::expect_error(
    prepare_human_proxy_transformed_columns(data_source, "x", "sqrt"),
    regexp = "Proxy-transformation inputs"
  )

  testthat::expect_error(
    prepare_human_proxy_transformed_columns(
      data_source = data_source,
      human_columns = "x",
      transformation = "log_offset",
      log_offsets = tibble::tibble(column = "z", offset = 1)
    ),
    regexp = "Proxy-transformation inputs"
  )
})
