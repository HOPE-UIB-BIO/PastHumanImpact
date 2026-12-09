testthat::test_that(
  "prepare_human_proxy_metric_rows() standardises both scales",
  {
    data_spatial <-
      tibble::tibble(
        analysis = "spatial_h1",
        profile = "zero_truncated",
        adjusted_balance = -0.3,
        lwr_95 = -0.4,
        upr_95 = -0.2,
        n_records = 100L,
        n_human_dominant = 20L
      )

    data_temporal <-
      tibble::tibble(
        analysis = "temporal_h1",
        profile = "signed",
        pooled_difference = 0.1,
        lwr_95 = -0.05,
        upr_95 = 0.2,
        n_units = 40L,
        n_human_greater = 10L,
        mean_difference = 0.08
      )

    res <-
      prepare_human_proxy_metric_rows(
        data_metric = dplyr::bind_rows(data_spatial, data_temporal)
      )

    testthat::expect_equal(dplyr::pull(res, "estimate"), base::c(-0.3, 0.1))
    testthat::expect_equal(dplyr::pull(res, "n_units"), base::c(100L, 40L))
    testthat::expect_equal(
      dplyr::pull(res, "n_human_greater"),
      base::c(20L, 10L)
    )
    testthat::expect_equal(
      dplyr::pull(res, "share_human_greater"),
      base::c(0.2, 0.25)
    )
    testthat::expect_equal(
      dplyr::pull(res, "outcome_class"),
      base::c("climate", "no_clear_dominance")
    )
    testthat::expect_false(
      base::any(
        base::c("adjusted_balance", "pooled_difference", "n_records") %in%
          base::names(res)
      )
    )
    testthat::expect_true("mean_difference" %in% base::names(res))

    res_spatial <-
      prepare_human_proxy_metric_rows(data_metric = data_spatial)

    testthat::expect_equal(dplyr::pull(res_spatial, "estimate"), -0.3)
  }
)

testthat::test_that(
  "prepare_human_proxy_metric_rows() validates inputs",
  {
    testthat::expect_error(
      prepare_human_proxy_metric_rows(
        data_metric = tibble::tibble(lwr_95 = 0, upr_95 = 1)
      ),
      regexp = "contract"
    )
  }
)
