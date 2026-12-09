testthat::test_that("resolve_pollen_count_filter() returns one setting", {
  res <-
    resolve_pollen_count_filter(
      data_filters = build_pollen_count_filters_fixture(),
      key_column = "pollen_count_filter_id",
      key_value = "target_300_min_150"
    )

  testthat::expect_type(res, "list")

  testthat::expect_true(
    base::all(purrr::map_int(res, base::length) == 1L)
  )

  testthat::expect_equal(purrr::chuck(res, "min_n_grains"), 150)

  testthat::expect_equal(purrr::chuck(res, "target_n_grains"), 300)

  testthat::expect_equal(
    base::names(res),
    base::colnames(build_pollen_count_filters_fixture())
  )
})

testthat::test_that("resolve_pollen_count_filter() looks up any key column", {
  res <-
    resolve_pollen_count_filter(
      data_filters = build_pollen_count_filters_fixture(),
      key_column = "h1_configuration_reference",
      key_value = "human_proxy_h1"
    )

  testthat::expect_equal(
    purrr::chuck(res, "pollen_count_filter_id"),
    "target_150_min_25"
  )
})

testthat::test_that("resolve_pollen_count_filter() validates its inputs", {
  data_filters <-
    build_pollen_count_filters_fixture()

  testthat::expect_error(
    resolve_pollen_count_filter(
      data_filters = "registry",
      key_column = "pollen_count_filter_id",
      key_value = "target_150_min_25"
    ),
    regexp = "lookup"
  )

  testthat::expect_error(
    resolve_pollen_count_filter(
      data_filters = data_filters,
      key_column = "unknown_column",
      key_value = "target_150_min_25"
    ),
    regexp = "lookup"
  )

  testthat::expect_error(
    resolve_pollen_count_filter(
      data_filters = data_filters,
      key_column = "pollen_count_filter_id",
      key_value = c("target_150_min_25", "target_300_min_150")
    ),
    regexp = "lookup"
  )

  testthat::expect_error(
    resolve_pollen_count_filter(
      data_filters = data_filters,
      key_column = "pollen_count_filter_id",
      key_value = NA_character_
    ),
    regexp = "lookup"
  )
})

testthat::test_that("resolve_pollen_count_filter() stops without one match", {
  testthat::expect_error(
    resolve_pollen_count_filter(
      data_filters = build_pollen_count_filters_fixture(),
      key_column = "pollen_count_filter_id",
      key_value = "target_500_min_150"
    ),
    regexp = "target_500_min_150"
  )

  testthat::expect_error(
    resolve_pollen_count_filter(
      data_filters = build_pollen_count_filters_fixture(),
      key_column = "percentage_samples",
      key_value = "50"
    ),
    regexp = "more than one"
  )
})
