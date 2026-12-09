testthat::test_that("build_human_overlap_specifications() resolves pairings", {
  data_profiles <-
    tibble::tribble(
      ~profile_id, ~analytical_unit, ~human_proxy, ~proxy_support,
      ~age_window, ~structural_control, ~enabled, ~configuration_reference,
      "ov_spd_kk10", "within_dataset", "spd_kk10", "spd_buffer",
      "common_cohort", "time", TRUE, "human_proxy_h1_overlap",
      "ov_hyde_kk10", "time_slice", "hyde_3_5_population_kk10",
      "spd_buffer", "common_cohort", "space", TRUE,
      "human_proxy_h1_overlap",
      "single_spd", "within_dataset", "spd", "spd_buffer",
      "common_cohort", "time", TRUE, "human_proxy_h1",
      "single_kk10", "within_dataset", "kk10", "spd_buffer",
      "common_cohort", "time", TRUE, "human_proxy_h1",
      "single_kk10_50", "within_dataset", "kk10", "radius_50km",
      "common_cohort", "time", TRUE, "human_proxy_h1",
      "slice_hyde", "time_slice", "hyde_3_5_population", "spd_buffer",
      "common_cohort", "space", TRUE, "human_proxy_h1",
      "slice_kk10", "time_slice", "kk10", "spd_buffer",
      "common_cohort", "space", TRUE, "human_proxy_h1"
    )

  data_windows <-
    tibble::tribble(
      ~human_proxy, ~age_window, ~window_id, ~age_min_bp, ~age_max_bp,
      "spd", "common_cohort", "cc_2000_8000", 2000, 8000,
      "kk10", "common_cohort", "cc_2000_8000", 2000, 8000,
      "hyde_3_5_population", "common_cohort", "cc_2000_8000", 2000, 8000
    )

  res <-
    build_human_overlap_specifications(
      data_profiles = data_profiles,
      data_windows = data_windows
    )

  testthat::expect_named(
    res,
    c(
      "model_id", "analytical_unit", "human_proxy", "demography_proxy",
      "land_use_proxy", "proxy_support", "age_window", "structural_control",
      "demography_column", "land_use_column", "window_id", "age_min_bp",
      "age_max_bp", "demography_profile_id", "land_use_profile_id"
    )
  )

  testthat::expect_equal(base::nrow(res), 2L)

  testthat::expect_identical(
    dplyr::pull(res, "demography_column"),
    c("spd__spd_buffer", "hyde_3_5_population__spd_buffer")
  )

  testthat::expect_identical(
    dplyr::pull(res, "land_use_column"),
    c("kk10__spd_buffer", "kk10__spd_buffer")
  )

  testthat::expect_identical(
    dplyr::pull(res, "demography_profile_id"),
    c("single_spd", "slice_hyde")
  )

  testthat::expect_identical(
    dplyr::pull(res, "land_use_profile_id"),
    c("single_kk10", "slice_kk10")
  )

  testthat::expect_identical(
    dplyr::pull(res, "window_id"),
    c("cc_2000_8000", "cc_2000_8000")
  )
})

testthat::test_that("build_human_overlap_specifications() stops on gaps", {
  data_profiles <-
    tibble::tribble(
      ~profile_id, ~analytical_unit, ~human_proxy, ~proxy_support,
      ~age_window, ~structural_control, ~enabled, ~configuration_reference,
      "ov_spd_kk10", "within_dataset", "spd_kk10", "spd_buffer",
      "common_cohort", "time", TRUE, "human_proxy_h1_overlap",
      "single_spd", "within_dataset", "spd", "spd_buffer",
      "common_cohort", "time", TRUE, "human_proxy_h1"
    )

  data_windows <-
    tibble::tribble(
      ~human_proxy, ~age_window, ~window_id, ~age_min_bp, ~age_max_bp,
      "spd", "native", "native_2000_11500", 2000, 11500,
      "kk10", "native", "native_500_8000", 500, 8000,
      "spd", "common_cohort", "cc_2000_8000", 2000, 8000,
      "kk10", "common_cohort", "cc_2000_8000", 2000, 8000
    )

  testthat::expect_error(
    build_human_overlap_specifications(
      data_profiles = data_profiles,
      data_windows = data_windows
    ),
    regexp = "single-proxy profile"
  )

  data_unsupported <-
    data_profiles |>
    dplyr::mutate(
      human_proxy = dplyr::if_else(
        .data[["profile_id"]] == "ov_spd_kk10",
        "spd_hyde",
        .data[["human_proxy"]]
      )
    )

  testthat::expect_error(
    build_human_overlap_specifications(
      data_profiles = data_unsupported,
      data_windows = data_windows
    ),
    regexp = "Unsupported"
  )

  data_native <-
    data_profiles |>
    dplyr::mutate(age_window = "native")

  testthat::expect_error(
    build_human_overlap_specifications(
      data_profiles = data_native,
      data_windows = data_windows
    ),
    regexp = "window"
  )
})

testthat::test_that("build_human_overlap_specifications() validates inputs", {
  testthat::expect_error(
    build_human_overlap_specifications(
      data_profiles = tibble::tibble(profile_id = "a"),
      data_windows = tibble::tibble()
    ),
    regexp = "contract"
  )
})
