testthat::test_that(
  "compute_spatial_importance_bootstrap_by_group() returns all levels",
  {
    data_records <-
      build_spatial_group_records_fixture()

    res_fit <-
      fit_spatial_importance(
        data_records = data_records,
        permutations = 19L,
        min_unique_locations = 10L,
        min_residual_df = 5L,
        distance_km = 50,
        seed = 900723L
      )

    res <-
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = res_fit,
        profile = "zero_truncated",
        n_bootstrap = 99L,
        seed = 900723L
      )

    testthat::expect_s3_class(res, "tbl_df")

    testthat::expect_named(
      res,
      c(
        "profile", "aggregation_level", "region", "adjusted_balance",
        "lwr_95", "upr_95", "n_records", "n_strata", "n_bootstrap",
        "n_failed_replicates"
      )
    )

    testthat::expect_equal(
      dplyr::pull(res, "aggregation_level"),
      c("overall", "region", "region")
    )

    testthat::expect_equal(dplyr::pull(res, "region"), c("All", "A", "B"))

    testthat::expect_equal(dplyr::pull(res, "n_records"), c(40L, 24L, 16L))

    testthat::expect_equal(dplyr::pull(res, "n_strata"), c(4L, 2L, 2L))

    testthat::expect_equal(
      dplyr::pull(res, "n_failed_replicates"),
      c(0L, 0L, 0L)
    )

    testthat::expect_true(
      base::all(dplyr::pull(res, "lwr_95") < dplyr::pull(res, "upr_95"))
    )

    vec_stored <-
      res_fit[["estimates"]] |>
      dplyr::filter(
        .data[["profile"]] == "zero_truncated",
        .data[["aggregation_level"]] %in% c("overall", "region")
      ) |>
      dplyr::arrange(
        .data[["aggregation_level"]] != "overall",
        .data[["region"]]
      ) |>
      dplyr::pull("adjusted_balance")

    testthat::expect_equal(
      dplyr::pull(res, "adjusted_balance"),
      vec_stored,
      tolerance = 1e-10
    )
  }
)

testthat::test_that(
  "compute_spatial_importance_bootstrap_by_group() keeps the overall row",
  {
    data_records <-
      build_spatial_group_records_fixture()

    res_fit <-
      fit_spatial_importance(
        data_records = data_records,
        permutations = 19L,
        min_unique_locations = 10L,
        min_residual_df = 5L,
        distance_km = 50,
        seed = 900723L
      )

    res <-
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = res_fit,
        profile = "signed",
        n_bootstrap = 99L,
        seed = 900723L
      )

    res_overall <-
      compute_spatial_importance_bootstrap(
        data_records = data_records,
        result_spatial_importance = res_fit,
        profile = "signed",
        n_bootstrap = 99L,
        seed = 900723L
      )

    data_overall <-
      res |>
      dplyr::filter(.data[["aggregation_level"]] == "overall") |>
      dplyr::select(
        dplyr::all_of(base::names(res_overall))
      )

    testthat::expect_identical(data_overall, res_overall)
  }
)

testthat::test_that(
  "compute_spatial_importance_bootstrap_by_group() equals one group",
  {
    data_records <-
      build_spatial_group_records_fixture() |>
      dplyr::mutate(region = "A")

    res_fit <-
      fit_spatial_importance(
        data_records = data_records,
        permutations = 19L,
        min_unique_locations = 10L,
        min_residual_df = 5L,
        distance_km = 50,
        seed = 900723L
      )

    res <-
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = res_fit,
        profile = "zero_truncated",
        n_bootstrap = 49L,
        seed = 900723L
      )

    testthat::expect_equal(base::nrow(res), 2L)

    vec_columns <-
      c("adjusted_balance", "lwr_95", "upr_95", "n_records", "n_strata")

    testthat::expect_equal(
      dplyr::select(
        dplyr::slice(res, 2L),
        dplyr::all_of(vec_columns)
      ),
      dplyr::select(
        dplyr::slice(res, 1L),
        dplyr::all_of(vec_columns)
      ),
      tolerance = 1e-10
    )
  }
)

testthat::test_that(
  "compute_spatial_importance_bootstrap_by_group() is local and stable",
  {
    data_records <-
      build_spatial_group_records_fixture()

    res_fit <-
      fit_spatial_importance(
        data_records = data_records,
        permutations = 19L,
        min_unique_locations = 10L,
        min_residual_df = 5L,
        distance_km = 50,
        seed = 900723L
      )

    set.seed(900723)

    value_before <-
      stats::runif(1)

    set.seed(900723)

    res_first <-
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = res_fit,
        profile = "zero_truncated",
        n_bootstrap = 49L,
        seed = 900723L
      )

    value_after <-
      stats::runif(1)

    res_second <-
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = res_fit,
        profile = "zero_truncated",
        n_bootstrap = 49L,
        seed = 900723L
      )

    testthat::expect_equal(base::nrow(res_first), 3L)

    testthat::expect_identical(res_first, res_second)

    testthat::expect_equal(value_before, value_after)
  }
)

testthat::test_that(
  "compute_spatial_importance_bootstrap_by_group() checks stored values",
  {
    data_records <-
      build_spatial_group_records_fixture()

    res_fit <-
      fit_spatial_importance(
        data_records = data_records,
        permutations = 19L,
        min_unique_locations = 10L,
        min_residual_df = 5L,
        distance_km = 50,
        seed = 900723L
      )

    data_estimates_shifted <-
      res_fit[["estimates"]] |>
      dplyr::mutate(
        adjusted_balance = dplyr::if_else(
          condition = .data[["aggregation_level"]] == "region" &
            .data[["region"]] == "B",
          true = .data[["adjusted_balance"]] + 0.1,
          false = .data[["adjusted_balance"]]
        )
      )

    res_fit_shifted <-
      purrr::assign_in(
        res_fit,
        where = "estimates",
        value = data_estimates_shifted
      )

    testthat::expect_error(
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = res_fit_shifted,
        profile = "zero_truncated",
        n_bootstrap = 9L
      ),
      regexp = "does not reproduce"
    )
  }
)

testthat::test_that(
  "compute_spatial_importance_bootstrap_by_group() validates its inputs",
  {
    data_records <-
      build_spatial_group_records_fixture()

    testthat::expect_error(
      compute_spatial_importance_bootstrap_by_group(
        data_records = dplyr::select(data_records, -"zero_weight"),
        result_spatial_importance = list(),
        profile = "zero_truncated"
      ),
      regexp = "data_records"
    )

    testthat::expect_error(
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = list(),
        profile = "zero_truncated"
      ),
      regexp = "result_spatial_importance"
    )

    testthat::expect_error(
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = list(),
        profile = "pure"
      ),
      regexp = "'profile' must be"
    )

    testthat::expect_error(
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = list(),
        profile = "zero_truncated",
        n_bootstrap = 0L
      ),
      regexp = "n_bootstrap"
    )

    testthat::expect_error(
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = list(),
        profile = "zero_truncated",
        seed = c(1L, 2L)
      ),
      regexp = "'seed' must be one number"
    )

    testthat::expect_error(
      compute_spatial_importance_bootstrap_by_group(
        data_records = data_records,
        result_spatial_importance = list(),
        profile = "zero_truncated",
        tolerance = -1
      ),
      regexp = "'tolerance' must be one non-negative number"
    )
  }
)
