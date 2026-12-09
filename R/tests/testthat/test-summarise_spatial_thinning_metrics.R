testthat::test_that(
  "summarise_spatial_thinning_metrics() summarises repetitions",
  {
    data_subset <-
      tibble::tibble(
        check = base::c(base::rep("thinning", 4), "all_records"),
        distance_km = base::c(250, 250, 250, 500, NA),
        profile = "zero_truncated",
        adjusted_balance = base::c(-0.2, -0.1, 0.1, -0.3, -0.25),
        n_records = base::c(50L, 52L, 54L, 30L, 100L),
        n_human_dominant = base::c(10L, 11L, 12L, 5L, 20L)
      )

    data_full <-
      tibble::tibble(profile = "zero_truncated", adjusted_balance = -0.25)

    res <-
      summarise_spatial_thinning_metrics(
        data_subset_metrics = data_subset,
        data_full_estimates = data_full
      )

    testthat::expect_named(
      res,
      base::c(
        "distance_km", "profile", "n_repetitions", "adjusted_balance",
        "lwr_95", "upr_95", "n_records", "n_human_dominant",
        "full_balance", "share_same_sign"
      )
    )
    testthat::expect_equal(base::nrow(res), 2L)

    res_250 <-
      dplyr::filter(res, .data[["distance_km"]] == 250)

    testthat::expect_equal(dplyr::pull(res_250, "n_repetitions"), 3L)
    testthat::expect_equal(dplyr::pull(res_250, "adjusted_balance"), -0.1)
    testthat::expect_equal(
      dplyr::pull(res_250, "lwr_95"),
      stats::quantile(base::c(-0.2, -0.1, 0.1), 0.025, names = FALSE)
    )
    testthat::expect_equal(dplyr::pull(res_250, "share_same_sign"), 2 / 3)
    testthat::expect_equal(dplyr::pull(res_250, "n_records"), 52L)
    testthat::expect_equal(dplyr::pull(res_250, "full_balance"), -0.25)
  }
)

testthat::test_that(
  "summarise_spatial_thinning_metrics() validates inputs",
  {
    testthat::expect_error(
      summarise_spatial_thinning_metrics(
        data_subset_metrics = tibble::tibble(check = "thinning"),
        data_full_estimates = tibble::tibble(
          profile = "signed",
          adjusted_balance = 0
        )
      ),
      regexp = "contract"
    )
  }
)
