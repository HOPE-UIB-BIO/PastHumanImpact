testthat::test_that("build_bootstrap_row_indices() keeps strata sizes", {
  data_units <-
    tibble::tibble(
      region = c(base::rep("a", 5L), base::rep("b", 3L), "c"),
      age = c(1:5, 1:3, 1)
    )

  res <-
    build_bootstrap_row_indices(
      data_source = data_units,
      n_bootstrap = 50L,
      seed = 900723L,
      strata_columns = "region"
    )

  testthat::expect_type(res, "list")

  testthat::expect_length(res, 50L)

  testthat::expect_true(
    base::all(purrr::map_int(res, base::length) == 9L)
  )

  vec_strata_ok <-
    res |>
    purrr::map_lgl(
      .f = ~ base::identical(
        base::sort(dplyr::pull(data_units, "region")[.x]),
        base::sort(dplyr::pull(data_units, "region"))
      )
    )

  testthat::expect_true(base::all(vec_strata_ok))

  testthat::expect_true(
    base::all(purrr::map_lgl(res, ~ 9L %in% .x))
  )
})

testthat::test_that("build_bootstrap_row_indices() draws moving blocks", {
  data_units <-
    tibble::tibble(
      region = base::rep("a", 6L),
      age = c(6, 1, 5, 2, 4, 3)
    )

  res <-
    build_bootstrap_row_indices(
      data_source = data_units,
      n_bootstrap = 40L,
      seed = 900723L,
      strata_columns = "region",
      order_column = "age",
      block_length = 3L
    )

  vec_blocks_ok <-
    res |>
    purrr::map_lgl(
      .f = ~ {
        vec_ages <-
          dplyr::pull(data_units, "age")[.x]

        base::all(base::diff(vec_ages[1:3]) == 1) &&
          base::all(base::diff(vec_ages[4:6]) == 1)
      }
    )

  testthat::expect_true(base::all(vec_blocks_ok))
})

testthat::test_that("build_bootstrap_row_indices() is reproducible", {
  data_units <-
    tibble::tibble(value = 1:20)

  set.seed(900723)

  vec_before <-
    stats::runif(1)

  res_first <-
    build_bootstrap_row_indices(
      data_source = data_units,
      n_bootstrap = 5L,
      seed = 1234L
    )

  res_second <-
    build_bootstrap_row_indices(
      data_source = data_units,
      n_bootstrap = 5L,
      seed = 1234L
    )

  testthat::expect_identical(res_first, res_second)

  set.seed(900723)

  testthat::expect_identical(stats::runif(1), vec_before)
})

testthat::test_that("build_bootstrap_row_indices() validates inputs", {
  data_units <-
    tibble::tibble(region = "a", age = 1)

  testthat::expect_error(
    build_bootstrap_row_indices(
      data_source = data_units,
      strata_columns = "missing"
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    build_bootstrap_row_indices(
      data_source = data_units,
      n_bootstrap = 0L
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    build_bootstrap_row_indices(
      data_source = data_units[0, ]
    ),
    regexp = "contract"
  )
})
