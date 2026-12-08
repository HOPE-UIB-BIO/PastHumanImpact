testthat::test_that(
  "summarise_residual_moran_tests() counts positive tests",
  {
    data_moran <-
      tibble::tibble(
        profile_id = c("a", "a", "a", "b"),
        moran_i = c(0.1, -0.2, NA, 0.3),
        positive_autocorrelation = c(TRUE, FALSE, NA, TRUE)
      )

    res <-
      summarise_residual_moran_tests(
        data_moran = data_moran,
        group_vars = "profile_id"
      )

    testthat::expect_equal(dplyr::pull(res, "n_tests"), c(2L, 1L))
    testthat::expect_equal(dplyr::pull(res, "n_positive"), c(1L, 1L))
    testthat::expect_equal(dplyr::pull(res, "share_positive"), c(0.5, 1))
    testthat::expect_equal(dplyr::pull(res, "median_moran_i"), c(-0.05, 0.3))
  }
)

testthat::test_that(
  "summarise_residual_moran_tests() validates inputs",
  {
    testthat::expect_error(
      summarise_residual_moran_tests(
        data_moran = tibble::tibble(moran_i = 0.1),
        group_vars = "profile_id"
      ),
      regexp = "contract"
    )
  }
)
