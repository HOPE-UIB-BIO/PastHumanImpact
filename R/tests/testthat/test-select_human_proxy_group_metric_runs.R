testthat::test_that(
  "select_human_proxy_group_metric_runs() keeps the two figure cells",
  {
    list_inputs <-
      build_group_metric_run_inputs_fixture()

    res <-
      select_human_proxy_group_metric_runs(
        data_comparison_runs = list_inputs[["data_comparison_runs"]],
        data_runs = list_inputs[["data_runs"]],
        data_support_map = list_inputs[["data_support_map"]],
        comparison_support = "spd_buffer",
        native_supports = c("spd_buffer", "not_applicable")
      )

    testthat::expect_s3_class(res, "tbl_df")

    testthat::expect_named(
      res,
      c(
        "gridded_support", "profile_id", "analysis", "human_proxy",
        "proxy_support", "age_window", "record_set"
      )
    )

    testthat::expect_equal(
      dplyr::pull(res, "profile_id"),
      c("spd_cc", "kk10_cc", "spd_nat", "kk10_nat", "events_nat")
    )

    testthat::expect_equal(
      dplyr::pull(res, "record_set"),
      base::rep(
        x = c("shared_records", "all_records"),
        times = c(2L, 3L)
      )
    )

    testthat::expect_equal(
      dplyr::pull(res, "gridded_support"),
      c(
        "spd_buffer", "spd_buffer", "spd_buffer", "spd_buffer",
        "not_applicable"
      )
    )
  }
)

testthat::test_that(
  "select_human_proxy_group_metric_runs() follows the chosen supports",
  {
    list_inputs <-
      build_group_metric_run_inputs_fixture()

    res <-
      select_human_proxy_group_metric_runs(
        data_comparison_runs = list_inputs[["data_comparison_runs"]],
        data_runs = list_inputs[["data_runs"]],
        data_support_map = list_inputs[["data_support_map"]],
        comparison_support = "radius_50km",
        native_supports = "radius_50km"
      )

    # SPD stays at its buffer in every comparison set.
    testthat::expect_equal(
      dplyr::pull(res, "profile_id"),
      c("kk10_r50_cc", "spd_nat", "kk10_r50_nat")
    )

    testthat::expect_error(
      select_human_proxy_group_metric_runs(
        data_comparison_runs = list_inputs[["data_comparison_runs"]],
        data_runs = list_inputs[["data_runs"]],
        data_support_map = list_inputs[["data_support_map"]],
        comparison_support = "spd_buffer",
        native_supports = c("spd_buffer", "radius_50km")
      ),
      regexp = "more than one"
    )
  }
)

testthat::test_that(
  "select_human_proxy_group_metric_runs() validates its inputs",
  {
    list_inputs <-
      build_group_metric_run_inputs_fixture()

    testthat::expect_error(
      select_human_proxy_group_metric_runs(
        data_comparison_runs = dplyr::select(
          list_inputs[["data_comparison_runs"]],
          -"gridded_support"
        ),
        data_runs = list_inputs[["data_runs"]],
        data_support_map = list_inputs[["data_support_map"]],
        comparison_support = "spd_buffer",
        native_supports = "spd_buffer"
      ),
      regexp = "data_comparison_runs"
    )

    testthat::expect_error(
      select_human_proxy_group_metric_runs(
        data_comparison_runs = list_inputs[["data_comparison_runs"]],
        data_runs = dplyr::select(list_inputs[["data_runs"]], -"age_window"),
        data_support_map = list_inputs[["data_support_map"]],
        comparison_support = "spd_buffer",
        native_supports = "spd_buffer"
      ),
      regexp = "data_runs"
    )

    testthat::expect_error(
      select_human_proxy_group_metric_runs(
        data_comparison_runs = list_inputs[["data_comparison_runs"]],
        data_runs = list_inputs[["data_runs"]],
        data_support_map = dplyr::select(
          list_inputs[["data_support_map"]],
          -"gridded_support"
        ),
        comparison_support = "spd_buffer",
        native_supports = "spd_buffer"
      ),
      regexp = "data_support_map"
    )

    testthat::expect_error(
      select_human_proxy_group_metric_runs(
        data_comparison_runs = list_inputs[["data_comparison_runs"]],
        data_runs = list_inputs[["data_runs"]],
        data_support_map = list_inputs[["data_support_map"]],
        comparison_support = c("spd_buffer", "radius_50km"),
        native_supports = "spd_buffer"
      ),
      regexp = "comparison_support"
    )

    testthat::expect_error(
      select_human_proxy_group_metric_runs(
        data_comparison_runs = list_inputs[["data_comparison_runs"]],
        data_runs = list_inputs[["data_runs"]],
        data_support_map = list_inputs[["data_support_map"]],
        comparison_support = "spd_buffer",
        native_supports = base::character()
      ),
      regexp = "native_supports"
    )
  }
)
