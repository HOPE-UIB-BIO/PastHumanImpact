testthat::test_that(
  "select_human_proxy_record_set_units() keeps shared records",
  {
    data_records <-
      tibble::tibble(
        dataset_id = c("1", "2", "3", "4"),
        zero_balance = c(0.1, -0.2, 0.3, 0.4)
      )

    data_comparison_units <-
      tibble::tibble(
        gridded_support = c("spd_buffer", "spd_buffer"),
        age_window = c("common_cohort", "native"),
        analysis = c("spatial_h1", "spatial_h1"),
        units = list(
          tibble::tibble(dataset_id = c("2", "4", "9")),
          tibble::tibble(dataset_id = "1")
        )
      )

    res <-
      select_human_proxy_record_set_units(
        data_units = data_records,
        data_comparison_units = data_comparison_units,
        record_set = "shared_records",
        analysis = "spatial_h1",
        gridded_support = "spd_buffer",
        age_window = "common_cohort"
      )

    testthat::expect_equal(dplyr::pull(res, "dataset_id"), c("2", "4"))

    testthat::expect_named(res, c("dataset_id", "zero_balance"))
  }
)

testthat::test_that(
  "select_human_proxy_record_set_units() keeps shared temporal units",
  {
    data_composition <-
      tidyr::expand_grid(
        region = c("A", "B"),
        age = c(1000, 1500),
        predictor = c("human", "climate", "space")
      ) |>
      dplyr::mutate(individual = 0.1)

    data_comparison_units <-
      tibble::tibble(
        gridded_support = "spd_buffer",
        age_window = "common_cohort",
        analysis = "temporal_h1",
        units = list(
          tibble::tibble(
            region = c("A", "B"),
            age = c(1500, 1000)
          )
        )
      )

    res <-
      select_human_proxy_record_set_units(
        data_units = data_composition,
        data_comparison_units = data_comparison_units,
        record_set = "shared_records",
        analysis = "temporal_h1",
        gridded_support = "spd_buffer",
        age_window = "common_cohort"
      )

    testthat::expect_equal(base::nrow(res), 6L)

    testthat::expect_setequal(
      stringr::str_c(
        dplyr::pull(res, "region"),
        dplyr::pull(res, "age")
      ),
      c("A1500", "B1000")
    )
  }
)

testthat::test_that(
  "select_human_proxy_record_set_units() keeps all records",
  {
    data_records <-
      tibble::tibble(
        dataset_id = c("1", "2", "3"),
        zero_balance = c(0.1, -0.2, 0.3)
      )

    res <-
      select_human_proxy_record_set_units(
        data_units = data_records,
        data_comparison_units = tibble::tibble(
          gridded_support = base::character(),
          age_window = base::character(),
          analysis = base::character(),
          units = list()
        ),
        record_set = "all_records",
        analysis = "spatial_h1",
        gridded_support = "spd_buffer",
        age_window = "native"
      )

    testthat::expect_identical(res, data_records)
  }
)

testthat::test_that(
  "select_human_proxy_record_set_units() needs one comparison set",
  {
    data_records <-
      tibble::tibble(dataset_id = c("1", "2"))

    data_comparison_units <-
      tibble::tibble(
        gridded_support = c("spd_buffer", "spd_buffer"),
        age_window = c("common_cohort", "common_cohort"),
        analysis = c("spatial_h1", "spatial_h1"),
        units = list(
          tibble::tibble(dataset_id = "1"),
          tibble::tibble(dataset_id = "2")
        )
      )

    testthat::expect_error(
      select_human_proxy_record_set_units(
        data_units = data_records,
        data_comparison_units = data_comparison_units,
        record_set = "shared_records",
        analysis = "spatial_h1",
        gridded_support = "spd_buffer",
        age_window = "common_cohort"
      ),
      regexp = "exactly one"
    )

    testthat::expect_error(
      select_human_proxy_record_set_units(
        data_units = data_records,
        data_comparison_units = data_comparison_units,
        record_set = "shared_records",
        analysis = "spatial_h1",
        gridded_support = "radius_50km",
        age_window = "common_cohort"
      ),
      regexp = "exactly one"
    )

    testthat::expect_error(
      select_human_proxy_record_set_units(
        data_units = data_records,
        data_comparison_units = dplyr::slice(data_comparison_units, 1L) |>
          dplyr::mutate(
            units = list(tibble::tibble(dataset_id = "9"))
          ),
        record_set = "shared_records",
        analysis = "spatial_h1",
        gridded_support = "spd_buffer",
        age_window = "common_cohort"
      ),
      regexp = "No unit"
    )
  }
)

testthat::test_that(
  "select_human_proxy_record_set_units() validates its inputs",
  {
    data_records <-
      tibble::tibble(dataset_id = c("1", "2"))

    data_comparison_units <-
      tibble::tibble(
        gridded_support = "spd_buffer",
        age_window = "common_cohort",
        analysis = "spatial_h1",
        units = list(tibble::tibble(dataset_id = "1"))
      )

    testthat::expect_error(
      select_human_proxy_record_set_units(
        data_units = dplyr::rename(data_records, id = "dataset_id"),
        data_comparison_units = data_comparison_units,
        record_set = "shared_records",
        analysis = "spatial_h1",
        gridded_support = "spd_buffer",
        age_window = "common_cohort"
      ),
      regexp = "data_units"
    )

    testthat::expect_error(
      select_human_proxy_record_set_units(
        data_units = data_records,
        data_comparison_units = dplyr::select(data_comparison_units, -"units"),
        record_set = "shared_records",
        analysis = "spatial_h1",
        gridded_support = "spd_buffer",
        age_window = "common_cohort"
      ),
      regexp = "data_comparison_units"
    )

    testthat::expect_error(
      select_human_proxy_record_set_units(
        data_units = data_records,
        data_comparison_units = data_comparison_units,
        record_set = "some_records",
        analysis = "spatial_h1",
        gridded_support = "spd_buffer",
        age_window = "common_cohort"
      ),
      regexp = "'record_set' must be"
    )

    testthat::expect_error(
      select_human_proxy_record_set_units(
        data_units = data_records,
        data_comparison_units = data_comparison_units,
        record_set = "shared_records",
        analysis = "regional_h1",
        gridded_support = "spd_buffer",
        age_window = "common_cohort"
      ),
      regexp = "'analysis' must be"
    )
  }
)
