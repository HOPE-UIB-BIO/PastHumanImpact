testthat::test_that(
  "resolve_store_pollen_count_filter() follows the store profile",
  {
    contracts <-
      tibble::tibble(
        script = c("R/a/pipeline.R", "R/a/pipeline.R"),
        store_relative_path = c("prep/pollen", "prep/pollen_strict"),
        script_profile = c("target_150_min_25", "target_300_min_150")
      )

    res <-
      resolve_store_pollen_count_filter(
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script = "R/a/pipeline.R",
        store = "D:/Data/Targets_data/prep/pollen_strict",
        data_storage_path = "D:/Data"
      )

    testthat::expect_type(res, "list")

    testthat::expect_equal(
      purrr::chuck(res, "pollen_count_filter_id"),
      "target_300_min_150"
    )

    testthat::expect_equal(purrr::chuck(res, "min_n_grains"), 150)

    res_baseline <-
      resolve_store_pollen_count_filter(
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script = "R/a/pipeline.R",
        store = "D:/Data/Targets_data/prep/pollen",
        data_storage_path = "D:/Data"
      )

    testthat::expect_equal(
      purrr::chuck(res_baseline, "pollen_count_filter_id"),
      "target_150_min_25"
    )
  }
)

testthat::test_that(
  "resolve_store_pollen_count_filter() defaults to the canonical filter",
  {
    contracts <-
      tibble::tibble(
        script = c("R/a/pipeline.R", "R/a/pipeline.R"),
        store_relative_path = c("prep/pollen", "prep/pollen_strict"),
        script_profile = c("target_150_min_25", "target_300_min_150")
      )

    res <-
      resolve_store_pollen_count_filter(
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script = "R/a/pipeline.R",
        store = "C:/Temp/_targets",
        data_storage_path = "D:/Data"
      )

    testthat::expect_equal(
      purrr::chuck(res, "pollen_count_filter_id"),
      "target_150_min_25"
    )

    testthat::expect_equal(purrr::chuck(res, "target_n_grains"), 150)
  }
)

testthat::test_that(
  "resolve_store_pollen_count_filter() rejects unknown profiles",
  {
    contracts <-
      tibble::tibble(
        script = "R/a/pipeline.R",
        store_relative_path = "prep/pollen_odd",
        script_profile = "target_500_min_150"
      )

    testthat::expect_error(
      resolve_store_pollen_count_filter(
        data_filters = build_pollen_count_filters_fixture(),
        data_contracts = contracts,
        script = "R/a/pipeline.R",
        store = "D:/Data/Targets_data/prep/pollen_odd",
        data_storage_path = "D:/Data"
      ),
      regexp = "target_500_min_150"
    )

    testthat::expect_error(
      resolve_store_pollen_count_filter(
        data_filters = "registry",
        data_contracts = contracts,
        script = "R/a/pipeline.R",
        store = "D:/Data/Targets_data/prep/pollen_odd",
        data_storage_path = "D:/Data"
      ),
      regexp = "filter"
    )
  }
)
