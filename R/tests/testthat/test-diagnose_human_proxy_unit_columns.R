testthat::test_that("diagnose_human_proxy_unit_columns() matches columns", {
  data_units <-
    tibble::tibble(
      dataset_id = base::c("a", "b"),
      data_merge = base::list(
        tibble::tibble(age = base::c(1000, 1500), x__old = base::c(1, 2)),
        tibble::tibble(age = base::c(1000, 1500), x__old = base::c(NA, 4))
      )
    )

  data_columns <-
    tibble::tibble(
      dataset_id = base::c("a", "a", "b", "b"),
      age = base::c(1000, 1500, 1000, 1500),
      x__new = base::c(1, 2, NA, 4)
    )

  res <-
    diagnose_human_proxy_unit_columns(
      data_units = data_units,
      data_proxy_columns = data_columns,
      column_pairs = base::c(x__old = "x__new"),
      outer_column = "dataset_id"
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_identical(
    base::names(res),
    base::c(
      "existing_column", "rebuilt_column", "n_rows", "n_compared",
      "n_missing_mismatch", "max_abs_difference"
    )
  )
  testthat::expect_identical(res[["n_rows"]], 4L)
  testthat::expect_identical(res[["n_compared"]], 3L)
  testthat::expect_identical(res[["n_missing_mismatch"]], 0L)
  testthat::expect_equal(res[["max_abs_difference"]], 0)
})

testthat::test_that("diagnose_human_proxy_unit_columns() reports differences", {
  data_units <-
    tibble::tibble(
      age = 1000,
      data_merge = base::list(
        tibble::tibble(dataset_id = base::c("a", "b"), x__old = base::c(1, NA))
      )
    )

  data_columns <-
    tibble::tibble(
      dataset_id = base::c("a", "b"),
      age = base::c(1000, 1000),
      x__new = base::c(1.5, 3)
    )

  res <-
    diagnose_human_proxy_unit_columns(
      data_units = data_units,
      data_proxy_columns = data_columns,
      column_pairs = base::c(x__old = "x__new"),
      outer_column = "age"
    )

  testthat::expect_identical(res[["n_compared"]], 1L)
  testthat::expect_identical(res[["n_missing_mismatch"]], 1L)
  testthat::expect_equal(res[["max_abs_difference"]], 0.5)
})

testthat::test_that("diagnose_human_proxy_unit_columns() checks its inputs", {
  data_units <-
    tibble::tibble(
      dataset_id = "a",
      data_merge = base::list(tibble::tibble(age = 1000, x__old = 1))
    )

  data_columns <-
    tibble::tibble(dataset_id = "a", age = 1000, x__new = 1)

  testthat::expect_error(
    diagnose_human_proxy_unit_columns(
      data_units = data_units,
      data_proxy_columns = data_columns,
      column_pairs = base::c(x__missing = "x__new"),
      outer_column = "dataset_id"
    ),
    "contract"
  )
  testthat::expect_error(
    diagnose_human_proxy_unit_columns(
      data_units = data_units,
      data_proxy_columns = data_columns,
      column_pairs = "x__new",
      outer_column = "dataset_id"
    ),
    "contract"
  )
})
