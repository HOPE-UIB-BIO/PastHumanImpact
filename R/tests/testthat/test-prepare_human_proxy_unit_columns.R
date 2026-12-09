testthat::test_that(
  "prepare_human_proxy_unit_columns() adds columns to record units",
  {
    data_units <-
      tibble::tibble(
        dataset_id = base::c("a", "b"),
        data_merge = base::list(
          tibble::tibble(age = base::c(2000, 2500), n0 = base::c(1, 2)),
          tibble::tibble(age = base::c(2000, 2500, 3000), n0 = base::c(3, 4, 5))
        )
      )

    data_columns <-
      tibble::tibble(
        dataset_id = base::c("a", "a", "b"),
        age = base::c(2000, 2500, 2500),
        kk10__cell = base::c(0.1, 0.2, 0.3)
      )

    res <-
      prepare_human_proxy_unit_columns(
        data_units = data_units,
        data_proxy_columns = data_columns,
        outer_column = "dataset_id"
      )

    testthat::expect_equal(base::nrow(res), 2L)
    testthat::expect_named(res, base::c("dataset_id", "data_merge"))
    testthat::expect_named(
      res[["data_merge"]][[1]],
      base::c("age", "n0", "kk10__cell")
    )
    testthat::expect_equal(
      dplyr::pull(res[["data_merge"]][[1]], "kk10__cell"),
      base::c(0.1, 0.2)
    )
    testthat::expect_equal(
      dplyr::pull(res[["data_merge"]][[2]], "kk10__cell"),
      base::c(NA, 0.3, NA)
    )
    testthat::expect_equal(
      dplyr::pull(res[["data_merge"]][[2]], "n0"),
      base::c(3, 4, 5)
    )
  }
)

testthat::test_that(
  "prepare_human_proxy_unit_columns() adds columns to age units",
  {
    data_units <-
      tibble::tibble(
        region = base::c("Europe", "Europe"),
        age = base::c(2000, 2500),
        data_merge = base::list(
          tibble::tibble(dataset_id = base::c("a", "b"), n0 = base::c(1, 2)),
          tibble::tibble(dataset_id = base::c("b", "c"), n0 = base::c(3, 4))
        )
      )

    data_columns <-
      tibble::tibble(
        dataset_id = base::c("a", "b", "b"),
        age = base::c(2000, 2000, 2500),
        spd__radius_250km = base::c(1, 2, 3)
      )

    res <-
      prepare_human_proxy_unit_columns(
        data_units = data_units,
        data_proxy_columns = data_columns,
        outer_column = "age"
      )

    testthat::expect_equal(
      dplyr::pull(res[["data_merge"]][[1]], "spd__radius_250km"),
      base::c(1, 2)
    )
    testthat::expect_equal(
      dplyr::pull(res[["data_merge"]][[2]], "spd__radius_250km"),
      base::c(3, NA)
    )
    testthat::expect_named(
      res[["data_merge"]][[2]],
      base::c("dataset_id", "n0", "spd__radius_250km")
    )
  }
)

testthat::test_that(
  "prepare_human_proxy_unit_columns() refuses to replace columns",
  {
    data_units <-
      tibble::tibble(
        dataset_id = "a",
        data_merge = base::list(
          tibble::tibble(age = 2000, kk10__cell = 0.5)
        )
      )

    data_columns <-
      tibble::tibble(dataset_id = "a", age = 2000, kk10__cell = 0.1)

    testthat::expect_error(
      prepare_human_proxy_unit_columns(
        data_units = data_units,
        data_proxy_columns = data_columns,
        outer_column = "dataset_id"
      ),
      regexp = "already exist"
    )
    testthat::expect_error(
      prepare_human_proxy_unit_columns(
        data_units = data_units,
        data_proxy_columns = dplyr::select(data_columns, -"age"),
        outer_column = "dataset_id"
      ),
      regexp = "contract"
    )
    testthat::expect_error(
      prepare_human_proxy_unit_columns(
        data_units = data_units,
        data_proxy_columns = dplyr::bind_rows(data_columns, data_columns),
        outer_column = "dataset_id"
      ),
      regexp = "contract"
    )
  }
)
