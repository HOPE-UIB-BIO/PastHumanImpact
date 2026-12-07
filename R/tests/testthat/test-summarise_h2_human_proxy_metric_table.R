testthat::test_that("summarise_h2_human_proxy_metric_table() builds rows", {
  data_metric_spd <-
    tibble::tibble(
      profile = c("zero_truncated", "signed"),
      pooled_difference = c(-0.2, -0.3),
      lwr_95 = c(-0.4, -0.5),
      upr_95 = c(-0.1, -0.1),
      mean_difference = c(-0.05, -0.06),
      n_units = c(10L, 12L),
      n_human_greater = c(3L, 3L),
      n_bootstrap = 49L,
      n_failed_replicates = 0L
    )

  data_metrics <-
    tibble::tibble(
      profile_id = c("spd_native", "spd_native"),
      group_set = c("common_groups", "all_estimable_groups"),
      result = base::list(
        base::list(metric = data_metric_spd, units = tibble::tibble()),
        base::list(metric = data_metric_spd, units = tibble::tibble())
      )
    )

  data_windows <-
    tibble::tibble(
      profile_id = "spd_native",
      human_proxy = "spd",
      human_predictor = "sqrt_spd",
      age_window = "native",
      age_from = 2000,
      age_to = 8500,
      window_id = "2000_8500"
    )

  res <-
    summarise_h2_human_proxy_metric_table(
      data_metrics = data_metrics,
      data_windows = data_windows
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c(
      "analysis", "profile_id", "human_proxy", "human_predictor",
      "age_window", "window_id", "group_set", "profile", "estimate",
      "lwr_95", "upr_95", "mean_difference", "n_units", "n_human_greater",
      "n_bootstrap", "n_failed_replicates"
    )
  )
  testthat::expect_identical(base::nrow(res), 4L)
  testthat::expect_identical(
    dplyr::pull(res, "group_set"),
    c(
      "all_estimable_groups", "all_estimable_groups", "common_groups",
      "common_groups"
    )
  )
  testthat::expect_identical(
    dplyr::pull(res, "profile"),
    c("signed", "zero_truncated", "signed", "zero_truncated")
  )
  testthat::expect_true(base::all(dplyr::pull(res, "analysis") == "h2"))
})

testthat::test_that("summarise_h2_human_proxy_metric_table() validates", {
  testthat::expect_error(
    summarise_h2_human_proxy_metric_table(
      data_metrics = tibble::tibble(profile_id = "a"),
      data_windows = tibble::tibble(profile_id = "a")
    ),
    regexp = "data_metrics"
  )
})
