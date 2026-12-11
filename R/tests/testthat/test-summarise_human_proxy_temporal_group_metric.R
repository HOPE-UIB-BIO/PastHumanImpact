testthat::test_that(
  "summarise_human_proxy_temporal_group_metric() returns all levels",
  {
    data_composition <-
      build_temporal_group_composition_fixture()

    res <-
      summarise_human_proxy_temporal_group_metric(
        data_composition = data_composition,
        block_length = 3L,
        n_bootstrap = 99L,
        seed = 900723L
      )

    testthat::expect_s3_class(res, "tbl_df")

    testthat::expect_named(
      res,
      c(
        "profile", "aggregation_level", "region", "pooled_difference",
        "lwr_95", "upr_95", "mean_difference", "n_units",
        "n_human_greater", "n_bootstrap", "n_failed_replicates"
      )
    )

    testthat::expect_equal(
      base::unique(dplyr::pull(res, "profile")),
      "zero_truncated"
    )

    testthat::expect_equal(
      dplyr::pull(res, "aggregation_level"),
      c("overall", "region", "region")
    )

    testthat::expect_equal(dplyr::pull(res, "region"), c("All", "A", "B"))

    testthat::expect_equal(dplyr::pull(res, "n_units"), c(10L, 8L, 2L))

    # Group B: (0.3 + 0.2) / (0.8 + 0.6).
    testthat::expect_equal(
      dplyr::pull(res, "pooled_difference")[[3]],
      0.5 / 1.4,
      tolerance = 1e-10
    )
  }
)

testthat::test_that(
  "summarise_human_proxy_temporal_group_metric() matches the overall",
  {
    data_composition <-
      build_temporal_group_composition_fixture()

    res <-
      summarise_human_proxy_temporal_group_metric(
        data_composition = data_composition,
        block_length = 3L,
        n_bootstrap = 99L,
        seed = 900723L
      )

    res_decision <-
      summarise_human_proxy_temporal_decision_metric(
        data_composition = data_composition,
        block_length = 3L,
        n_bootstrap = 99L,
        seed = 900723L
      )

    vec_columns <-
      c(
        "pooled_difference", "lwr_95", "upr_95", "mean_difference",
        "n_units", "n_human_greater", "n_bootstrap", "n_failed_replicates"
      )

    data_decision <-
      res_decision[["metric"]] |>
      dplyr::filter(.data[["profile"]] == "zero_truncated") |>
      dplyr::select(dplyr::all_of(vec_columns))

    data_overall <-
      res |>
      dplyr::filter(.data[["aggregation_level"]] == "overall") |>
      dplyr::select(dplyr::all_of(vec_columns))

    testthat::expect_equal(data_overall, data_decision, tolerance = 1e-12)
  }
)

testthat::test_that(
  "summarise_human_proxy_temporal_group_metric() bootstraps each group",
  {
    data_composition <-
      build_temporal_group_composition_fixture()

    res <-
      summarise_human_proxy_temporal_group_metric(
        data_composition = data_composition,
        block_length = 3L,
        n_bootstrap = 99L,
        seed = 900723L
      )

    data_units_a <-
      data_composition |>
      dplyr::filter(.data[["region"]] == "A") |>
      tidyr::pivot_wider(
        names_from = "predictor",
        values_from = "individual"
      )

    res_interval_a <-
      compute_temporal_allocation_bootstrap(
        data_units = data_units_a,
        profile = "zero_truncated",
        block_length = 3L,
        n_bootstrap = 99L,
        seed = 900723L
      )

    data_group_a <-
      dplyr::filter(res, .data[["region"]] == "A")

    testthat::expect_equal(
      dplyr::pull(data_group_a, "lwr_95"),
      dplyr::pull(res_interval_a, "lwr_95"),
      tolerance = 1e-12
    )

    testthat::expect_equal(
      dplyr::pull(data_group_a, "upr_95"),
      dplyr::pull(res_interval_a, "upr_95"),
      tolerance = 1e-12
    )

    testthat::expect_true(
      dplyr::pull(data_group_a, "lwr_95") < dplyr::pull(data_group_a, "upr_95")
    )

    # Group B has fewer units than one block, so every replicate repeats it.
    data_group_b <-
      dplyr::filter(res, .data[["region"]] == "B")

    testthat::expect_equal(
      dplyr::pull(data_group_b, "lwr_95"),
      dplyr::pull(data_group_b, "pooled_difference"),
      tolerance = 1e-12
    )

    testthat::expect_equal(
      dplyr::pull(data_group_b, "upr_95"),
      dplyr::pull(data_group_b, "pooled_difference"),
      tolerance = 1e-12
    )
  }
)

testthat::test_that(
  "summarise_human_proxy_temporal_group_metric() checks unit content",
  {
    data_incomplete <-
      build_temporal_group_composition_fixture() |>
      dplyr::filter(
        !(.data[["region"]] == "B" &
          .data[["age"]] == 1000 &
          .data[["predictor"]] == "space")
      )

    testthat::expect_error(
      summarise_human_proxy_temporal_group_metric(
        data_composition = data_incomplete,
        n_bootstrap = 9L
      ),
      regexp = "exactly one"
    )
  }
)

testthat::test_that(
  "summarise_human_proxy_temporal_group_metric() validates its inputs",
  {
    data_composition <-
      build_temporal_group_composition_fixture()

    testthat::expect_error(
      summarise_human_proxy_temporal_group_metric(
        data_composition = dplyr::select(data_composition, -"individual")
      ),
      regexp = "data_composition"
    )

    testthat::expect_error(
      summarise_human_proxy_temporal_group_metric(
        data_composition = dplyr::slice(data_composition, 0L)
      ),
      regexp = "data_composition"
    )

    testthat::expect_error(
      summarise_human_proxy_temporal_group_metric(
        data_composition = data_composition,
        block_length = 0L
      ),
      regexp = "block_length"
    )

    testthat::expect_error(
      summarise_human_proxy_temporal_group_metric(
        data_composition = data_composition,
        n_bootstrap = 0L
      ),
      regexp = "'n_bootstrap' must be one number of at least 1"
    )

    testthat::expect_error(
      summarise_human_proxy_temporal_group_metric(
        data_composition = data_composition,
        seed = "a"
      ),
      regexp = "'seed' must be one number"
    )
  }
)
