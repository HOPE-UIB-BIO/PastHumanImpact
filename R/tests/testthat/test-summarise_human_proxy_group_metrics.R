testthat::test_that(
  "summarise_human_proxy_group_metrics() binds both scales",
  {
    list_runs <-
      build_group_metric_runs_fixture()

    res <-
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 10L,
        min_group_units = 6L
      )

    testthat::expect_s3_class(res, "tbl_df")

    testthat::expect_named(
      res,
      c(
        "analysis", "record_set", "gridded_support", "age_window",
        "profile_id", "human_proxy", "proxy_support", "profile",
        "aggregation_level", "continental_group", "estimate", "lwr_95",
        "upr_95", "n_units", "min_units", "n_human_greater", "n_strata",
        "n_bootstrap", "n_failed_replicates", "interval_status",
        "outcome_class"
      )
    )

    testthat::expect_equal(
      dplyr::pull(res, "aggregation_level"),
      base::rep(
        x = c("overall", "continental_group", "continental_group"),
        times = 2L
      )
    )

    testthat::expect_equal(
      dplyr::pull(res, "min_units"),
      base::rep(
        x = c(10L, 6L),
        each = 3L
      )
    )

    testthat::expect_equal(
      dplyr::pull(res, "analysis"),
      base::rep(
        x = c("spatial_h1", "temporal_h1"),
        each = 3L
      )
    )

    testthat::expect_equal(
      dplyr::pull(res, "continental_group"),
      base::rep(
        x = c("All", "A", "B"),
        times = 2L
      )
    )

    testthat::expect_equal(
      dplyr::pull(res, "estimate"),
      c(0.2, -0.05, 0.1, -0.25, -0.3, 0.1)
    )

    testthat::expect_equal(
      dplyr::pull(res, "n_units"),
      c(40L, 37L, 3L, 12L, 10L, 2L)
    )

    testthat::expect_equal(
      dplyr::pull(res, "n_human_greater"),
      c(25L, 23L, 2L, 3L, 2L, 1L)
    )

    testthat::expect_equal(
      dplyr::pull(res, "n_strata"),
      c(5L, 4L, 1L, NA, NA, NA)
    )
  }
)

testthat::test_that(
  "summarise_human_proxy_group_metrics() reports intervals by size",
  {
    list_runs <-
      build_group_metric_runs_fixture()

    res <-
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 10L,
        min_group_units = 6L
      )

    testthat::expect_equal(
      dplyr::pull(res, "interval_status"),
      c(
        "estimated", "estimated", "too_few_units",
        "estimated", "not_estimated", "too_few_units"
      )
    )

    testthat::expect_equal(
      dplyr::pull(res, "lwr_95"),
      c(0.1, -0.2, NA, -0.4, NA, NA)
    )

    testthat::expect_equal(
      dplyr::pull(res, "upr_95"),
      c(0.3, 0.1, NA, -0.1, NA, NA)
    )

    res_lenient <-
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 3L,
        min_group_units = 2L
      )

    testthat::expect_equal(
      dplyr::pull(res_lenient, "interval_status"),
      c(
        "estimated", "estimated", "estimated",
        "estimated", "not_estimated", "estimated"
      )
    )
  }
)

testthat::test_that(
  "summarise_human_proxy_group_metrics() classifies overall rows only",
  {
    list_runs <-
      build_group_metric_runs_fixture()

    res <-
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 10L,
        min_group_units = 6L
      )

    testthat::expect_equal(
      dplyr::pull(res, "outcome_class"),
      c("human", NA, NA, "climate", NA, NA)
    )
  }
)

testthat::test_that(
  "summarise_human_proxy_group_metrics() validates its inputs",
  {
    list_runs <-
      build_group_metric_runs_fixture()

    testthat::expect_error(
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = dplyr::select(
          list_runs[["spatial"]],
          -"metric"
        ),
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 10L,
        min_group_units = 6L
      ),
      regexp = "data_metrics_spatial"
    )

    testthat::expect_error(
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = base::as.list(list_runs[["temporal"]]),
        min_group_records = 10L,
        min_group_units = 6L
      ),
      regexp = "data_metrics_temporal"
    )

    testthat::expect_error(
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 0L,
        min_group_units = 6L
      ),
      regexp = "min_group_records"
    )

    testthat::expect_error(
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 10L,
        min_group_units = c(6L, 7L)
      ),
      regexp = "min_group_units"
    )
  }
)
