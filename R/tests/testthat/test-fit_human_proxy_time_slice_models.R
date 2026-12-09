testthat::test_that(
  "fit_human_proxy_time_slice_models() fits every unit of the window",
  {
    list_fixture <-
      build_time_slice_records_fixture()

    res <-
      fit_human_proxy_time_slice_models(
        data_record_units = purrr::chuck(list_fixture, "data_record_units"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        data_specification = purrr::chuck(list_fixture, "data_specification"),
        config = purrr::chuck(list_fixture, "config"),
        response_vars = purrr::chuck(list_fixture, "response_vars"),
        slice_set = "shared_records"
      )

    testthat::expect_type(res, "list")

    testthat::expect_named(
      res,
      c(
        "units", "climate", "climate_used", "status", "compositions",
        "estimable_units"
      )
    )

    data_units <-
      purrr::chuck(res, "units")

    testthat::expect_equal(
      base::colnames(data_units),
      c("slice_set", "region", "age", "n_samples")
    )

    testthat::expect_equal(dplyr::pull(data_units, "age"), c(2000, 2500))

    testthat::expect_equal(dplyr::pull(data_units, "n_samples"), c(30L, 30L))

    testthat::expect_true(
      base::all(dplyr::pull(data_units, "slice_set") == "shared_records")
    )

    testthat::expect_equal(
      base::nrow(purrr::chuck(res, "climate")),
      2L
    )

    testthat::expect_equal(base::nrow(purrr::chuck(res, "status")), 2L)

    data_compositions <-
      purrr::chuck(res, "compositions")

    testthat::expect_true(
      base::all(
        c("region", "age", "predictor", "allocation", "status") %in%
          base::colnames(data_compositions)
      )
    )

    data_estimable <-
      purrr::chuck(res, "estimable_units")

    testthat::expect_true(
      base::all(
        dplyr::pull(data_estimable, "predictor") %in%
          c("human", "climate", "space")
      )
    )

    testthat::expect_lte(
      base::nrow(data_estimable),
      base::nrow(data_compositions)
    )
  }
)

testthat::test_that(
  "fit_human_proxy_time_slice_models() keeps only the given records",
  {
    list_fixture <-
      build_time_slice_records_fixture()

    res <-
      fit_human_proxy_time_slice_models(
        data_record_units = purrr::chuck(list_fixture, "data_record_units") |>
          dplyr::slice(1:20),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        data_specification = purrr::chuck(list_fixture, "data_specification"),
        config = purrr::chuck(list_fixture, "config"),
        response_vars = purrr::chuck(list_fixture, "response_vars"),
        slice_set = "subset"
      )

    testthat::expect_equal(
      dplyr::pull(purrr::chuck(res, "units"), "n_samples"),
      c(20L, 20L)
    )
  }
)

testthat::test_that(
  "fit_human_proxy_time_slice_models() reports units with too few records",
  {
    list_fixture <-
      build_time_slice_records_fixture(n_records = 8L)

    list_config <-
      purrr::chuck(list_fixture, "config") |>
      purrr::assign_in(where = "min_unique_locations", value = 10L)

    res <-
      fit_human_proxy_time_slice_models(
        data_record_units = purrr::chuck(list_fixture, "data_record_units"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        data_specification = purrr::chuck(list_fixture, "data_specification"),
        config = list_config,
        response_vars = purrr::chuck(list_fixture, "response_vars"),
        slice_set = "small"
      )

    data_status <-
      purrr::chuck(res, "status")

    testthat::expect_equal(base::nrow(data_status), 2L)

    testthat::expect_false(
      base::any(dplyr::pull(data_status, "status") == "spatial_model_estimated")
    )

    testthat::expect_equal(
      base::nrow(purrr::chuck(res, "estimable_units")),
      0L
    )
  }
)

testthat::test_that(
  "fit_human_proxy_time_slice_models() validates its inputs",
  {
    list_fixture <-
      build_time_slice_records_fixture()

    testthat::expect_error(
      fit_human_proxy_time_slice_models(
        data_record_units = dplyr::select(
          purrr::chuck(list_fixture, "data_record_units"),
          -"data_merge"
        ),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        data_specification = purrr::chuck(list_fixture, "data_specification"),
        config = purrr::chuck(list_fixture, "config"),
        response_vars = purrr::chuck(list_fixture, "response_vars"),
        slice_set = "shared_records"
      ),
      regexp = "contract"
    )

    testthat::expect_error(
      fit_human_proxy_time_slice_models(
        data_record_units = purrr::chuck(list_fixture, "data_record_units"),
        data_meta = dplyr::select(
          purrr::chuck(list_fixture, "data_meta"),
          -"region"
        ),
        data_specification = purrr::chuck(list_fixture, "data_specification"),
        config = purrr::chuck(list_fixture, "config"),
        response_vars = purrr::chuck(list_fixture, "response_vars"),
        slice_set = "shared_records"
      ),
      regexp = "contract"
    )

    testthat::expect_error(
      fit_human_proxy_time_slice_models(
        data_record_units = purrr::chuck(list_fixture, "data_record_units"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        data_specification = dplyr::bind_rows(
          purrr::chuck(list_fixture, "data_specification"),
          purrr::chuck(list_fixture, "data_specification")
        ),
        config = purrr::chuck(list_fixture, "config"),
        response_vars = purrr::chuck(list_fixture, "response_vars"),
        slice_set = "shared_records"
      ),
      regexp = "contract"
    )

    testthat::expect_error(
      fit_human_proxy_time_slice_models(
        data_record_units = purrr::chuck(list_fixture, "data_record_units"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        data_specification = dplyr::mutate(
          purrr::chuck(list_fixture, "data_specification"),
          analytical_unit = "within_dataset"
        ),
        config = purrr::chuck(list_fixture, "config"),
        response_vars = purrr::chuck(list_fixture, "response_vars"),
        slice_set = "shared_records"
      ),
      regexp = "contract"
    )

    testthat::expect_error(
      fit_human_proxy_time_slice_models(
        data_record_units = purrr::chuck(list_fixture, "data_record_units"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        data_specification = purrr::chuck(list_fixture, "data_specification"),
        config = purrr::chuck(list_fixture, "config")[c("seed", "max_cor")],
        response_vars = purrr::chuck(list_fixture, "response_vars"),
        slice_set = "shared_records"
      ),
      regexp = "contract"
    )

    testthat::expect_error(
      fit_human_proxy_time_slice_models(
        data_record_units = purrr::chuck(list_fixture, "data_record_units"),
        data_meta = purrr::chuck(list_fixture, "data_meta"),
        data_specification = purrr::chuck(list_fixture, "data_specification"),
        config = purrr::chuck(list_fixture, "config"),
        response_vars = purrr::chuck(list_fixture, "response_vars"),
        slice_set = c("a", "b")
      ),
      regexp = "contract"
    )
  }
)
