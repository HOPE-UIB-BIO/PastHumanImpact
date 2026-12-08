testthat::test_that(
  "summarise_spatial_balance_moran() pairs stages",
  {
    data_moran <-
      tibble::tibble(
        profile_id = "run",
        profile = "zero_truncated",
        stage = c("unfiltered", "residual", "unfiltered", "residual"),
        spatial_scope = c("global", "global", "global", "global"),
        spatial_group = c("All", "All", "Europe", "Europe"),
        distance_km = c(250, 250, 400, 400),
        n_records = c(100L, 100L, 40L, 40L),
        moran_i = c(0.1, 0.02, -0.01, 0.03),
        p_greater = c(0.001, 0.2, 0.6, 0.1),
        positive_autocorrelation = c(TRUE, FALSE, FALSE, FALSE)
      )

    res <-
      summarise_spatial_balance_moran(data_moran = data_moran)

    testthat::expect_equal(base::nrow(res), 2L)
    testthat::expect_equal(dplyr::pull(res, "moran_i_before"), c(0.1, -0.01))
    testthat::expect_equal(dplyr::pull(res, "moran_i_after"), c(0.02, 0.03))
    testthat::expect_equal(
      dplyr::pull(res, "moved_towards_zero"),
      c(TRUE, FALSE)
    )
    testthat::expect_equal(
      dplyr::pull(res, "positive_before"),
      c(TRUE, FALSE)
    )
  }
)

testthat::test_that(
  "summarise_spatial_balance_moran() validates inputs",
  {
    testthat::expect_error(
      summarise_spatial_balance_moran(
        data_moran = tibble::tibble(stage = "other")
      ),
      regexp = "contract"
    )
  }
)
