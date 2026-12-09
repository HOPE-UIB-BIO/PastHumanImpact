testthat::test_that("select_human_proxy_layer_ages() keeps near ages", {
  res <-
    select_human_proxy_layer_ages(
      target_ages_bp = c(3000, 2000, 2500, 3500, 1000),
      source_ages_bp = c(2950, 1950, 1050, 950),
      max_distance_years = 50
    )

  testthat::expect_type(res, "double")
  testthat::expect_equal(res, c(1000, 2000, 3000))
})

testthat::test_that("select_human_proxy_layer_ages() uses the tolerance", {
  res_strict <-
    select_human_proxy_layer_ages(
      target_ages_bp = c(2000, 2500),
      source_ages_bp = 1950,
      max_distance_years = 0
    )

  res_wide <-
    select_human_proxy_layer_ages(
      target_ages_bp = c(2000, 2500, 2000),
      source_ages_bp = 1950,
      max_distance_years = 550
    )

  testthat::expect_length(res_strict, 0L)
  testthat::expect_equal(res_wide, c(2000, 2500))
})

testthat::test_that("select_human_proxy_layer_ages() validates inputs", {
  testthat::expect_error(
    select_human_proxy_layer_ages(
      target_ages_bp = c(2000, NA),
      source_ages_bp = 1950
    ),
    regexp = "Layer-age inputs"
  )

  testthat::expect_error(
    select_human_proxy_layer_ages(
      target_ages_bp = 2000,
      source_ages_bp = 1950,
      max_distance_years = -1
    ),
    regexp = "Layer-age inputs"
  )

  testthat::expect_error(
    select_human_proxy_layer_ages(
      target_ages_bp = "2000",
      source_ages_bp = 1950
    ),
    regexp = "Layer-age inputs"
  )
})
