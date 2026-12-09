testthat::test_that("prepare_climate_principal_component_columns() works", {
  set.seed(900723)

  data_source <-
    tibble::tibble(
      age = base::seq_len(20),
      a = stats::rnorm(20),
      b = stats::rnorm(20),
      c = stats::rnorm(20)
    )

  res <-
    prepare_climate_principal_component_columns(
      data_source = data_source,
      climate_candidates = c("a", "b", "c"),
      min_variance_explained = 0.9
    )

  mat_scaled <-
    base::scale(base::as.matrix(data_source[, c("a", "b", "c")]))

  vec_share <-
    base::cumsum(stats::prcomp(mat_scaled)[["sdev"]]^2) / 3

  n_expected <-
    base::which(vec_share >= 0.9)[1]

  vec_kept <-
    res |>
    dplyr::select(dplyr::starts_with("climate_pc_")) |>
    purrr::map_lgl(.f = ~ base::all(!base::is.na(.x)))

  testthat::expect_named(
    res,
    c("age", "a", "b", "c", "climate_pc_1", "climate_pc_2", "climate_pc_3")
  )
  testthat::expect_equal(base::sum(vec_kept), n_expected)
  testthat::expect_equal(
    base::unname(vec_kept),
    base::seq_len(3) <= n_expected
  )
  testthat::expect_equal(
    stats::cor(dplyr::pull(res, "climate_pc_1"), dplyr::pull(res, "a"))^2,
    stats::cor(stats::prcomp(mat_scaled)[["x"]][, 1], data_source[["a"]])^2,
    tolerance = 1e-8
  )
})

testthat::test_that("prepare_climate_principal_component_columns() reduces", {
  data_source <-
    tibble::tibble(
      a = c(1, 2, 3, 4, 5),
      b = c(2, 4, 6, 8, 10.1),
      c = c(7, 7, 7, 7, 7)
    )

  res <-
    prepare_climate_principal_component_columns(
      data_source = data_source,
      climate_candidates = c("a", "b", "c"),
      column_prefix = "pc"
    )

  testthat::expect_true(base::all(!base::is.na(dplyr::pull(res, "pc1"))))
  testthat::expect_true(base::all(base::is.na(dplyr::pull(res, "pc2"))))
  testthat::expect_true(base::all(base::is.na(dplyr::pull(res, "pc3"))))
})

testthat::test_that("prepare_climate_principal_component_columns() edges", {
  data_one <-
    tibble::tibble(a = c(1, 2, 3), b = c(NA, 1, 2))

  res_one <-
    prepare_climate_principal_component_columns(
      data_source = data_one,
      climate_candidates = c("a", "b")
    )

  testthat::expect_equal(
    dplyr::pull(res_one, "climate_pc_1"),
    c(-1, 0, 1),
    tolerance = 1e-8
  )
  testthat::expect_true(
    base::all(base::is.na(dplyr::pull(res_one, "climate_pc_2")))
  )

  data_none <-
    tibble::tibble(a = c(1, 1), b = c(2, 2))

  res_none <-
    prepare_climate_principal_component_columns(
      data_source = data_none,
      climate_candidates = c("a", "b")
    )

  testthat::expect_true(
    base::all(base::is.na(dplyr::pull(res_none, "climate_pc_1")))
  )
  testthat::expect_type(dplyr::pull(res_none, "climate_pc_1"), "double")
})

testthat::test_that("prepare_climate_principal_component_columns() checks", {
  data_source <-
    tibble::tibble(a = c(1, 2, 3))

  testthat::expect_error(
    prepare_climate_principal_component_columns(data_source, "z"),
    regexp = "Climate-component inputs"
  )

  testthat::expect_error(
    prepare_climate_principal_component_columns(
      data_source = data_source,
      climate_candidates = "a",
      min_variance_explained = 1.5
    ),
    regexp = "Climate-component inputs"
  )
})
