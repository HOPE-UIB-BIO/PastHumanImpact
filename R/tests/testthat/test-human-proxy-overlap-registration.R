testthat::test_that("overlap profiles cover both pairings and scales", {
  data_profiles <-
    readr::read_csv(
      here::here("R", "analyses", "00_profiles", "analysis_profiles.csv"),
      show_col_types = FALSE
    )

  data_selected <-
    data_profiles |>
    dplyr::filter(
      .data[["configuration_reference"]] == "human_proxy_h1_overlap"
    )

  testthat::expect_equal(base::nrow(data_selected), 4L)

  testthat::expect_setequal(
    dplyr::pull(data_selected, "human_proxy"),
    c("spd_kk10", "hyde_3_5_population_kk10")
  )

  testthat::expect_setequal(
    dplyr::pull(data_selected, "analytical_unit"),
    c("within_dataset", "time_slice")
  )

  testthat::expect_true(
    base::all(dplyr::pull(data_selected, "profile_role") == "sensitivity")
  )

  testthat::expect_true(
    base::all(dplyr::pull(data_selected, "age_window") == "common_cohort")
  )

  testthat::expect_true(
    base::all(dplyr::pull(data_selected, "proxy_support") == "spd_buffer")
  )

  testthat::expect_invisible(validate_analysis_profiles(data_profiles))
})

testthat::test_that("overlap profiles resolve to existing single-proxy runs", {
  data_profiles <-
    load_analysis_profiles(
      here::here("R", "analyses", "00_profiles", "analysis_profiles.csv")
    )

  data_windows <-
    tibble::tibble(
      human_proxy = c("spd", "kk10", "hyde_3_5_population"),
      age_window = "common_cohort",
      window_id = "common_cohort_2000_8000",
      age_min_bp = 2000,
      age_max_bp = 8000
    )

  data_specs <-
    build_human_overlap_specifications(
      data_profiles = data_profiles,
      data_windows = data_windows
    )

  testthat::expect_equal(base::nrow(data_specs), 4L)

  testthat::expect_true(
    base::all(
      c(
        dplyr::pull(data_specs, "demography_profile_id"),
        dplyr::pull(data_specs, "land_use_profile_id")
      ) %in%
        dplyr::pull(data_profiles, "profile_id")
    )
  )
})

testthat::test_that("overlap pipelines are registered", {
  data_profiles <-
    readr::read_csv(
      here::here("R", "analyses", "00_profiles", "analysis_profiles.csv"),
      show_col_types = FALSE
    ) |>
    dplyr::filter(
      .data[["configuration_reference"]] == "human_proxy_h1_overlap"
    )

  data_contracts <-
    readr::read_csv(
      here::here("R", "analyses", "00_profiles", "pipeline_contracts.csv"),
      show_col_types = FALSE
    )

  data_runs <-
    data_contracts |>
    dplyr::filter(
      .data[["pipeline_id"]] %in% dplyr::pull(data_profiles, "profile_id")
    )

  testthat::expect_equal(base::nrow(data_runs), 4L)

  testthat::expect_equal(
    dplyr::pull(data_runs, "store_relative_path"),
    stringr::str_c(
      "analyses_h1/human_proxy_overlap/",
      dplyr::pull(data_runs, "pipeline_id")
    )
  )

  testthat::expect_equal(
    dplyr::pull(data_runs, "script_profile"),
    dplyr::pull(data_runs, "pipeline_id")
  )

  testthat::expect_true(
    "h1_human_proxy_overlap_summary" %in%
      dplyr::pull(data_contracts, "pipeline_id")
  )

  testthat::expect_invisible(
    withr::with_dir(
      new = here::here(),
      code = validate_pipeline_contract_registry(data_contracts)
    )
  )
})
