testthat::test_that(
  "summarise_human_proxy_robustness_comparison() flags class changes",
  {
    data_metrics <-
      tibble::tibble(
        check = "neighbourhood_size",
        variant = base::c("cell", "cell", "radius_10km"),
        analysis = "spatial_h1",
        human_proxy = "kk10",
        age_window = "common_cohort",
        profile = base::c("zero_truncated", "signed", "zero_truncated"),
        estimate = base::c(0.1, -0.1, 0.05),
        lwr_95 = base::c(0.05, -0.2, -0.01),
        upr_95 = base::c(0.2, -0.05, 0.1),
        outcome_class = base::c("human", "climate", "no_clear_dominance"),
        n_units = base::c(100L, 100L, 90L),
        share_human_greater = base::c(0.6, 0.4, 0.5)
      )

    data_baseline <-
      tibble::tibble(
        analysis = "spatial_h1",
        human_proxy = "kk10",
        age_window = "common_cohort",
        profile = base::c("zero_truncated", "signed"),
        estimate = base::c(0.09, 0.02),
        lwr_95 = base::c(0.07, 0.01),
        upr_95 = base::c(0.12, 0.03),
        outcome_class = base::c("human", "human"),
        n_units = base::c(110L, 110L),
        share_human_greater = base::c(0.63, 0.63)
      )

    res <-
      summarise_human_proxy_robustness_comparison(
        data_metrics = data_metrics,
        data_baseline = data_baseline
      )

    testthat::expect_equal(base::nrow(res), 3L)
    testthat::expect_equal(
      dplyr::pull(res, "class_changed"),
      base::c(FALSE, TRUE, TRUE)
    )
    testthat::expect_equal(
      dplyr::pull(res, "baseline_estimate"),
      base::c(0.09, 0.02, 0.09)
    )
    testthat::expect_equal(
      dplyr::pull(res, "is_headline_profile"),
      base::c(TRUE, FALSE, TRUE)
    )
    testthat::expect_true("baseline_share_human_greater" %in% base::names(res))
  }
)

testthat::test_that(
  "summarise_human_proxy_robustness_comparison() validates inputs",
  {
    data_baseline <-
      tibble::tibble(
        analysis = "spatial_h1",
        human_proxy = "kk10",
        age_window = "common_cohort",
        profile = base::c("signed", "signed"),
        estimate = 0,
        lwr_95 = 0,
        upr_95 = 0,
        outcome_class = "human",
        n_units = 1L,
        share_human_greater = 0
      )

    testthat::expect_error(
      summarise_human_proxy_robustness_comparison(
        data_metrics = data_baseline[1, ],
        data_baseline = data_baseline
      ),
      regexp = "contract"
    )
  }
)
