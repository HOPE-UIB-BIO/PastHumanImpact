testthat::test_that(
  "fit_human_proxy_temporal_h1_run() returns unit and metric tables",
  {
    base::set.seed(900723)

    list_fixture <-
      build_human_proxy_run_fixture()

    data_spec <-
      list_fixture[["specifications"]] |>
      dplyr::filter(.data[["model_id"]] == "slice_run")

    data_units_other <-
      list_fixture[["slice_units"]] |>
      dplyr::slice(1) |>
      dplyr::mutate(slice_set = "native_set")

    res <-
      fit_human_proxy_temporal_h1_run(
        data_slice_units = dplyr::bind_rows(
          list_fixture[["slice_units"]],
          data_units_other
        ),
        data_slice_climate = list_fixture[["slice_climate"]],
        specification = data_spec,
        response_vars = base::c("r1", "r2"),
        config = list_fixture[["config"]]
      )

    testthat::expect_type(res, "list")
    testthat::expect_named(
      res,
      base::c(
        "status", "selection", "components", "unique_adjusted_r2",
        "residual_moran", "remaining_spatial_test", "compositions",
        "estimable_units", "climate_used", "metric", "units"
      )
    )
    testthat::expect_equal(
      base::nrow(res[["status"]]),
      base::nrow(list_fixture[["slice_units"]])
    )
    testthat::expect_true(
      base::all(dplyr::pull(res[["metric"]], "analysis") == "temporal_h1")
    )
    testthat::expect_equal(
      dplyr::pull(res[["metric"]], "profile"),
      base::c("zero_truncated", "signed", "exclude_negative")
    )
    testthat::expect_true(
      base::all(dplyr::pull(res[["units"]], "profile_id") == "slice_run")
    )
    testthat::expect_equal(
      base::nrow(res[["climate_used"]]),
      base::nrow(list_fixture[["slice_units"]])
    )
  }
)

testthat::test_that(
  "fit_human_proxy_temporal_h1_run() restricts ages and checks inputs",
  {
    base::set.seed(900723)

    list_fixture <-
      build_human_proxy_run_fixture()

    data_spec <-
      list_fixture[["specifications"]] |>
      dplyr::filter(.data[["model_id"]] == "slice_run") |>
      dplyr::mutate(age_max_bp = 4000)

    res <-
      fit_human_proxy_temporal_h1_run(
        data_slice_units = list_fixture[["slice_units"]],
        data_slice_climate = list_fixture[["slice_climate"]],
        specification = data_spec,
        response_vars = "r1",
        config = list_fixture[["config"]]
      )

    testthat::expect_true(
      base::all(dplyr::pull(res[["status"]], "age") <= 4000)
    )

    testthat::expect_error(
      fit_human_proxy_temporal_h1_run(
        data_slice_units = list_fixture[["slice_units"]],
        data_slice_climate = list_fixture[["slice_climate"]],
        specification = list_fixture[["specifications"]] |>
          dplyr::filter(.data[["model_id"]] == "record_run"),
        response_vars = "r1",
        config = list_fixture[["config"]]
      ),
      regexp = "contract"
    )
  }
)
