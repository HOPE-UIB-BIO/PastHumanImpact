testthat::test_that(
  "fit_human_proxy_spatial_h1_run() returns record and metric tables",
  {
    base::set.seed(900723)

    list_fixture <-
      build_human_proxy_run_fixture()

    data_spec <-
      list_fixture[["specifications"]] |>
      dplyr::filter(.data[["model_id"]] == "record_run")

    data_units_other <-
      list_fixture[["record_units"]] |>
      dplyr::slice(1) |>
      dplyr::mutate(window_id = "other_window", dataset_id = "extra")

    res <-
      fit_human_proxy_spatial_h1_run(
        data_record_units = dplyr::bind_rows(
          list_fixture[["record_units"]],
          data_units_other
        ),
        data_record_climate = list_fixture[["record_climate"]],
        data_meta = list_fixture[["meta"]],
        specification = data_spec,
        response_vars = base::c("r1", "r2"),
        config = list_fixture[["config"]]
      )

    testthat::expect_type(res, "list")
    testthat::expect_named(
      res,
      base::c(
        "status", "components", "unique_adjusted_r2", "residual_moran",
        "balance_records", "estimable_units", "climate_used", "metric",
        "estimates", "moran_diagnostics"
      )
    )
    testthat::expect_equal(base::nrow(res[["status"]]), 24L)
    testthat::expect_false(
      "extra" %in% dplyr::pull(res[["status"]], "dataset_id")
    )
    testthat::expect_true(
      base::all(dplyr::pull(res[["status"]], "profile_id") == "record_run")
    )
    testthat::expect_equal(
      dplyr::pull(res[["metric"]], "profile"),
      base::c("zero_truncated", "signed", "exclude_negative")
    )
    testthat::expect_true(
      base::all(dplyr::pull(res[["metric"]], "analysis") == "spatial_h1")
    )
    testthat::expect_equal(
      dplyr::pull(res[["metric"]], "n_records")[1],
      base::nrow(res[["estimable_units"]])
    )
    testthat::expect_equal(
      base::nrow(res[["climate_used"]]),
      24L
    )
  }
)

testthat::test_that(
  "fit_human_proxy_spatial_h1_run() is reproducible and checks inputs",
  {
    base::set.seed(900723)

    list_fixture <-
      build_human_proxy_run_fixture()

    data_spec <-
      list_fixture[["specifications"]] |>
      dplyr::filter(.data[["model_id"]] == "record_run")

    list_args <-
      base::list(
        data_record_units = list_fixture[["record_units"]],
        data_record_climate = list_fixture[["record_climate"]],
        data_meta = list_fixture[["meta"]],
        specification = data_spec,
        response_vars = "r1",
        config = list_fixture[["config"]]
      )

    res_first <-
      base::do.call(fit_human_proxy_spatial_h1_run, list_args)

    res_second <-
      base::do.call(fit_human_proxy_spatial_h1_run, list_args)

    testthat::expect_identical(res_first[["metric"]], res_second[["metric"]])

    list_wrong <-
      list_args

    list_wrong[["specification"]] <-
      list_fixture[["specifications"]] |>
      dplyr::filter(.data[["model_id"]] == "slice_run")

    testthat::expect_error(
      base::do.call(fit_human_proxy_spatial_h1_run, list_wrong),
      regexp = "contract"
    )

    list_no_config <-
      list_args

    list_no_config[["config"]] <-
      base::list(seed = 1L)

    testthat::expect_error(
      base::do.call(fit_human_proxy_spatial_h1_run, list_no_config),
      regexp = "contract"
    )
  }
)
