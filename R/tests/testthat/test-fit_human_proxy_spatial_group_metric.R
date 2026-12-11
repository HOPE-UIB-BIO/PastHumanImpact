testthat::test_that(
  "fit_human_proxy_spatial_group_metric() reports groups and counts",
  {
    data_records <-
      build_spatial_group_records_fixture()

    res <-
      fit_human_proxy_spatial_group_metric(
        data_records = data_records,
        n_bootstrap = 49L,
        seed = 900723L,
        permutations = 19L,
        min_unique_locations = 10L,
        min_residual_df = 5L,
        distance_km = 50
      )

    testthat::expect_s3_class(res, "tbl_df")

    testthat::expect_named(
      res,
      c(
        "profile", "aggregation_level", "region", "adjusted_balance",
        "lwr_95", "upr_95", "n_records", "n_human_dominant", "n_strata",
        "n_bootstrap", "n_failed_replicates"
      )
    )

    testthat::expect_equal(
      base::unique(dplyr::pull(res, "profile")),
      "zero_truncated"
    )

    testthat::expect_equal(dplyr::pull(res, "region"), c("All", "A", "B"))

    vec_balance <-
      dplyr::pull(data_records, "zero_balance")

    vec_group <-
      dplyr::pull(data_records, "region")

    testthat::expect_identical(
      dplyr::pull(res, "n_human_dominant"),
      c(
        base::sum(vec_balance > 0),
        base::sum(vec_balance[vec_group == "A"] > 0),
        base::sum(vec_balance[vec_group == "B"] > 0)
      )
    )
  }
)

testthat::test_that(
  "fit_human_proxy_spatial_group_metric() matches the decision metric",
  {
    data_records <-
      build_spatial_group_records_fixture()

    res <-
      fit_human_proxy_spatial_group_metric(
        data_records = data_records,
        n_bootstrap = 49L,
        seed = 900723L,
        permutations = 19L,
        min_unique_locations = 10L,
        min_residual_df = 5L,
        distance_km = 50
      )

    res_decision <-
      fit_human_proxy_spatial_decision_metric(
        data_records = data_records,
        n_bootstrap = 49L,
        seed = 900723L,
        permutations = 19L,
        min_unique_locations = 10L,
        min_residual_df = 5L,
        distance_km = 50
      )

    vec_columns <-
      c("adjusted_balance", "lwr_95", "upr_95", "n_records")

    data_decision <-
      res_decision[["metric"]] |>
      dplyr::filter(.data[["profile"]] == "zero_truncated") |>
      dplyr::select(dplyr::all_of(vec_columns))

    data_overall <-
      res |>
      dplyr::filter(.data[["aggregation_level"]] == "overall") |>
      dplyr::select(dplyr::all_of(vec_columns))

    testthat::expect_equal(data_overall, data_decision, tolerance = 1e-12)

    data_regional <-
      res_decision[["estimates"]] |>
      dplyr::filter(
        .data[["profile"]] == "zero_truncated",
        .data[["aggregation_level"]] == "region"
      ) |>
      dplyr::arrange(.data[["region"]])

    testthat::expect_equal(
      dplyr::pull(
        dplyr::filter(res, .data[["aggregation_level"]] == "region"),
        "adjusted_balance"
      ),
      dplyr::pull(data_regional, "adjusted_balance"),
      tolerance = 1e-10
    )
  }
)

testthat::test_that(
  "fit_human_proxy_spatial_group_metric() validates its inputs",
  {
    data_records <-
      build_spatial_group_records_fixture()

    testthat::expect_error(
      fit_human_proxy_spatial_group_metric(
        data_records = dplyr::select(data_records, -"zero_balance")
      ),
      regexp = "data_records"
    )

    testthat::expect_error(
      fit_human_proxy_spatial_group_metric(
        data_records = dplyr::slice(data_records, 0L)
      ),
      regexp = "data_records"
    )

    testthat::expect_error(
      fit_human_proxy_spatial_group_metric(
        data_records = dplyr::bind_rows(
          data_records,
          dplyr::slice(data_records, 1L)
        )
      ),
      regexp = "data_records"
    )

    testthat::expect_error(
      fit_human_proxy_spatial_group_metric(
        data_records = data_records,
        n_bootstrap = 0L
      ),
      regexp = "'n_bootstrap' must be one number of at least 1"
    )

    testthat::expect_error(
      fit_human_proxy_spatial_group_metric(
        data_records = data_records,
        seed = "a"
      ),
      regexp = "'seed' must be one number"
    )
  }
)
