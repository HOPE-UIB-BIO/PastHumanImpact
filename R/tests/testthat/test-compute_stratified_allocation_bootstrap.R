testthat::test_that("compute_stratified_allocation_bootstrap() resamples", {
  data_units <-
    tibble::tibble(
      region = c("Europe", "Europe", "Europe", "Asia", "Asia"),
      human = c(0.1, 0.2, 0.05, 0.3, 0.1),
      climate = c(0.3, 0.1, 0.4, 0.1, 0.2),
      space = 0
    )

  res <-
    compute_stratified_allocation_bootstrap(
      data_units = data_units,
      profile = c("zero_truncated", "signed"),
      n_bootstrap = 199L,
      seed = 900723L
    )

  res_again <-
    compute_stratified_allocation_bootstrap(
      data_units = data_units,
      profile = c("zero_truncated", "signed"),
      n_bootstrap = 199L,
      seed = 900723L
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c("profile", "lwr_95", "upr_95", "n_bootstrap", "n_failed_replicates")
  )
  testthat::expect_identical(dplyr::pull(res, "profile"), c(
    "zero_truncated", "signed"
  ))
  testthat::expect_identical(res, res_again)
  testthat::expect_true(
    base::all(dplyr::pull(res, "lwr_95") <= dplyr::pull(res, "upr_95"))
  )
  testthat::expect_true(base::all(dplyr::pull(res, "lwr_95") >= -1))
  testthat::expect_true(base::all(dplyr::pull(res, "upr_95") <= 1))
})

testthat::test_that("compute_stratified_allocation_bootstrap() keeps strata", {
  data_units <-
    tibble::tibble(
      region = c("Europe", "Asia"),
      human = c(0.4, 0.1),
      climate = c(0.1, 0.4),
      space = 0
    )

  res <-
    compute_stratified_allocation_bootstrap(
      data_units = data_units,
      profile = "signed",
      n_bootstrap = 99L,
      seed = 900723L
    )

  testthat::expect_equal(dplyr::pull(res, "lwr_95"), 0, tolerance = 1e-8)
  testthat::expect_equal(dplyr::pull(res, "upr_95"), 0, tolerance = 1e-8)
  testthat::expect_identical(dplyr::pull(res, "n_failed_replicates"), 0L)
})

testthat::test_that("compute_stratified_allocation_bootstrap() validates", {
  testthat::expect_error(
    compute_stratified_allocation_bootstrap(
      data_units = tibble::tibble(human = 1, climate = 1, space = 0)
    ),
    regexp = "Stratified bootstrap"
  )
  testthat::expect_error(
    compute_stratified_allocation_bootstrap(
      data_units = tibble::tibble(
        region = "a", human = 1, climate = 1, space = 0
      ),
      n_bootstrap = 0
    ),
    regexp = "Stratified bootstrap"
  )
})
