testthat::test_that("compute_human_proxy_within_unit_correlation() works", {
  data_units <-
    tibble::tibble(
      dataset_id = c("a", "b", "c"),
      data_merge = base::list(
        tibble::tibble(d = c(1, 2, 3, 4), l = c(2, 4, 6, 8.5)),
        tibble::tibble(d = c(1, 2, NA, 4, 5), l = c(1, 1, 1, 1, 1)),
        tibble::tibble(d = c(1, NA, 3), l = c(2, 3, 1))
      )
    )

  res <-
    compute_human_proxy_within_unit_correlation(
      data_units = data_units,
      unit_columns = "dataset_id",
      demography_column = "d",
      land_use_column = "l"
    )

  testthat::expect_named(res, c("dataset_id", "n_pairs", "correlation"))

  testthat::expect_identical(dplyr::pull(res, "n_pairs"), c(4L, 4L, 2L))

  testthat::expect_equal(
    dplyr::pull(res, "correlation")[1],
    stats::cor(c(1, 2, 3, 4), c(2, 4, 6, 8.5)),
    tolerance = 1e-12
  )

  testthat::expect_true(base::is.na(dplyr::pull(res, "correlation")[2]))

  testthat::expect_true(base::is.na(dplyr::pull(res, "correlation")[3]))
})

testthat::test_that("compute_human_proxy_within_unit_correlation() validates", {
  data_units <-
    tibble::tibble(
      dataset_id = "a",
      data_merge = base::list(tibble::tibble(d = 1:4))
    )

  testthat::expect_error(
    compute_human_proxy_within_unit_correlation(
      data_units = data_units,
      unit_columns = "dataset_id",
      demography_column = "d",
      land_use_column = "l"
    ),
    regexp = "proxy column"
  )

  testthat::expect_error(
    compute_human_proxy_within_unit_correlation(
      data_units = data_units,
      unit_columns = "missing",
      demography_column = "d",
      land_use_column = "l"
    ),
    regexp = "contract"
  )
})

testthat::test_that("compute_human_proxy_within_unit_correlation() empty", {
  data_units <-
    tibble::tibble(
      dataset_id = base::character(),
      data_merge = base::list()
    )

  res <-
    compute_human_proxy_within_unit_correlation(
      data_units = data_units,
      unit_columns = "dataset_id",
      demography_column = "d",
      land_use_column = "l"
    )

  testthat::expect_equal(base::nrow(res), 0L)

  testthat::expect_named(res, c("dataset_id", "n_pairs", "correlation"))
})
