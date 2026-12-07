testthat::test_that("diagnose_temporal_trend_stability() summarises chains", {
  mat_trend_draws <-
    base::matrix(
      data = c(
        0, 1, 2,
        0, 1, 2,
        0.1, 1.1, 2.1,
        0.1, 1.1, 2.1
      ),
      nrow = 4,
      byrow = TRUE,
      dimnames = base::list(NULL, c("500", "1000", "1500"))
    )

  res <-
    diagnose_temporal_trend_stability(
      mat_trend_draws = mat_trend_draws,
      vec_chain = c(1L, 1L, 2L, 2L),
      vec_is_divergent = c(FALSE, FALSE, FALSE, TRUE),
      vec_observed_mean = c(0, 1, 2)
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c(
      "trend_range", "median_ci95_width", "chain_spread_rel_range",
      "chain_spread_rel_ci", "min_cor_chain_vs_full",
      "nondiv_vs_full_rel_range", "cor_trend_vs_raw",
      "rmse_trend_vs_raw_rel_range"
    )
  )
  testthat::expect_equal(dplyr::pull(res, "trend_range"), 2)
  testthat::expect_equal(dplyr::pull(res, "chain_spread_rel_range"), 0.05)
  testthat::expect_equal(dplyr::pull(res, "min_cor_chain_vs_full"), 1)
  testthat::expect_equal(
    dplyr::pull(res, "nondiv_vs_full_rel_range"),
    (0.05 - 0.1 / 3) / 2
  )
  testthat::expect_equal(dplyr::pull(res, "cor_trend_vs_raw"), 1)
  testthat::expect_equal(
    dplyr::pull(res, "rmse_trend_vs_raw_rel_range"),
    0.025
  )
})

testthat::test_that("diagnose_temporal_trend_stability() no divergences", {
  mat_trend_draws <-
    base::matrix(
      data = c(0, 1, 0.2, 1.2),
      nrow = 2,
      byrow = TRUE
    )

  res <-
    diagnose_temporal_trend_stability(
      mat_trend_draws = mat_trend_draws,
      vec_chain = c(1L, 2L),
      vec_is_divergent = c(FALSE, FALSE),
      vec_observed_mean = c(0, 1)
    )

  testthat::expect_true(
    base::is.na(dplyr::pull(res, "nondiv_vs_full_rel_range"))
  )
})

testthat::test_that("diagnose_temporal_trend_stability() validates input", {
  testthat::expect_error(
    diagnose_temporal_trend_stability(
      mat_trend_draws = base::matrix(0, nrow = 2, ncol = 2),
      vec_chain = 1L,
      vec_is_divergent = c(FALSE, FALSE),
      vec_observed_mean = c(0, 1)
    ),
    regexp = "one value per draw"
  )

  testthat::expect_error(
    diagnose_temporal_trend_stability(
      mat_trend_draws = base::matrix(0, nrow = 2, ncol = 2),
      vec_chain = c(1L, 2L),
      vec_is_divergent = c(FALSE, FALSE),
      vec_observed_mean = 0
    ),
    regexp = "one value per age"
  )
})
