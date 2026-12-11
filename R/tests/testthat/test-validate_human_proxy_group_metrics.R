testthat::test_that(
  "validate_human_proxy_group_metrics() accepts reproduced rows",
  {
    list_runs <-
      build_group_metric_runs_fixture()

    data_group_metrics <-
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 10L,
        min_group_units = 6L
      )

    data_outcome_metrics <-
      data_group_metrics |>
      dplyr::filter(.data[["aggregation_level"]] == "overall") |>
      dplyr::select(
        dplyr::all_of(c(
          "analysis", "profile_id", "gridded_support", "age_window",
          "record_set", "profile", "estimate", "lwr_95", "upr_95",
          "n_units"
        ))
      ) |>
      dplyr::mutate(estimate = .data[["estimate"]] + 1e-12)

    res <-
      validate_human_proxy_group_metrics(
        data_group_metrics = data_group_metrics,
        data_outcome_metrics = data_outcome_metrics,
        tolerance = 1e-10
      )

    testthat::expect_s3_class(res, "tbl_df")

    testthat::expect_named(
      res,
      c(
        "analysis", "profile_id", "gridded_support", "age_window",
        "record_set", "profile", "max_abs_difference", "is_same_n_units",
        "is_reproduced"
      )
    )

    testthat::expect_equal(base::nrow(res), 2L)

    testthat::expect_true(base::all(dplyr::pull(res, "is_reproduced")))

    testthat::expect_true(
      base::all(dplyr::pull(res, "max_abs_difference") < 1e-10)
    )
  }
)

testthat::test_that(
  "validate_human_proxy_group_metrics() treats two missing bounds alike",
  {
    list_runs <-
      build_group_metric_runs_fixture()

    data_group_metrics <-
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 10L,
        min_group_units = 6L
      ) |>
      dplyr::mutate(
        lwr_95 = NA_real_,
        upr_95 = NA_real_
      )

    data_outcome_metrics <-
      data_group_metrics |>
      dplyr::filter(.data[["aggregation_level"]] == "overall") |>
      dplyr::select(
        dplyr::all_of(c(
          "analysis", "profile_id", "gridded_support", "age_window",
          "record_set", "profile", "estimate", "lwr_95", "upr_95",
          "n_units"
        ))
      )

    res <-
      validate_human_proxy_group_metrics(
        data_group_metrics = data_group_metrics,
        data_outcome_metrics = data_outcome_metrics
      )

    testthat::expect_true(base::all(dplyr::pull(res, "is_reproduced")))
  }
)

testthat::test_that(
  "validate_human_proxy_group_metrics() stops on differences",
  {
    list_runs <-
      build_group_metric_runs_fixture()

    data_group_metrics <-
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 10L,
        min_group_units = 6L
      )

    data_outcome_metrics <-
      data_group_metrics |>
      dplyr::filter(.data[["aggregation_level"]] == "overall") |>
      dplyr::select(
        dplyr::all_of(c(
          "analysis", "profile_id", "gridded_support", "age_window",
          "record_set", "profile", "estimate", "lwr_95", "upr_95",
          "n_units"
        ))
      )

    testthat::expect_error(
      validate_human_proxy_group_metrics(
        data_group_metrics = data_group_metrics,
        data_outcome_metrics = dplyr::mutate(
          data_outcome_metrics,
          upr_95 = .data[["upr_95"]] + 0.01
        )
      ),
      regexp = "do not reproduce"
    )

    testthat::expect_error(
      validate_human_proxy_group_metrics(
        data_group_metrics = data_group_metrics,
        data_outcome_metrics = dplyr::mutate(
          data_outcome_metrics,
          n_units = .data[["n_units"]] + 1L
        )
      ),
      regexp = "do not reproduce"
    )

    testthat::expect_error(
      validate_human_proxy_group_metrics(
        data_group_metrics = data_group_metrics,
        data_outcome_metrics = dplyr::slice(data_outcome_metrics, 1L)
      ),
      regexp = "exactly one"
    )

    testthat::expect_error(
      validate_human_proxy_group_metrics(
        data_group_metrics = data_group_metrics,
        data_outcome_metrics = dplyr::bind_rows(
          data_outcome_metrics,
          dplyr::slice(data_outcome_metrics, 1L)
        )
      ),
      regexp = "exactly one"
    )
  }
)

testthat::test_that(
  "validate_human_proxy_group_metrics() validates its inputs",
  {
    list_runs <-
      build_group_metric_runs_fixture()

    data_group_metrics <-
      summarise_human_proxy_group_metrics(
        data_metrics_spatial = list_runs[["spatial"]],
        data_metrics_temporal = list_runs[["temporal"]],
        min_group_records = 10L,
        min_group_units = 6L
      )

    testthat::expect_error(
      validate_human_proxy_group_metrics(
        data_group_metrics = dplyr::select(data_group_metrics, -"estimate"),
        data_outcome_metrics = data_group_metrics
      ),
      regexp = "data_group_metrics"
    )

    testthat::expect_error(
      validate_human_proxy_group_metrics(
        data_group_metrics = data_group_metrics,
        data_outcome_metrics = dplyr::select(data_group_metrics, -"n_units")
      ),
      regexp = "data_outcome_metrics"
    )

    testthat::expect_error(
      validate_human_proxy_group_metrics(
        data_group_metrics = data_group_metrics,
        data_outcome_metrics = data_group_metrics,
        tolerance = -1
      ),
      regexp = "tolerance"
    )
  }
)
