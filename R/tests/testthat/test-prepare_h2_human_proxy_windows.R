testthat::test_that("prepare_h2_human_proxy_windows() resolves windows", {
  data_profiles <-
    tidyr::expand_grid(
      human_proxy = c("spd", "kk10", "hyde_3_5_land_use"),
      age_window = c("common_cohort", "native")
    ) |>
    dplyr::mutate(
      profile_id = stringr::str_c(
        "h2_", .data[["human_proxy"]], "_", .data[["age_window"]]
      ),
      proxy_support = "spd_buffer"
    )

  data_values <-
    dplyr::bind_rows(
      tibble::tibble(proxy = "spd", age_bp = base::seq(2000, 11500, 500)),
      tibble::tibble(proxy = "kk10", age_bp = base::seq(500, 8000, 500)),
      tibble::tibble(
        proxy = "hyde_3_5_land_use",
        age_bp = base::seq(500, 11500, 500)
      )
    ) |>
    dplyr::mutate(
      dataset_id = "d1",
      support = "spd_buffer",
      value_transformed = 0.1
    )

  res <-
    prepare_h2_human_proxy_windows(
      data_profiles = data_profiles,
      data_values = data_values
    ) |>
    dplyr::arrange(.data[["profile_id"]])

  data_native <-
    res |>
    dplyr::filter(.data[["age_window"]] == "native") |>
    dplyr::arrange(.data[["human_proxy"]])

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c(
      "profile_id", "human_proxy", "human_predictor", "age_window",
      "age_from", "age_to", "window_id"
    )
  )
  testthat::expect_identical(base::nrow(res), 6L)
  testthat::expect_true(
    base::all(
      res |>
        dplyr::filter(.data[["age_window"]] == "common_cohort") |>
        dplyr::pull("window_id") == "2000_8000"
    )
  )
  testthat::expect_identical(
    dplyr::pull(data_native, "window_id"),
    c("500_8500", "500_8000", "2000_8500")
  )
  testthat::expect_identical(
    dplyr::pull(data_native, "human_predictor"),
    c("hyde_3_5_land_use", "kk10", "sqrt_spd")
  )
})

testthat::test_that("prepare_h2_human_proxy_windows() validates inputs", {
  data_values <-
    tibble::tibble(
      dataset_id = "d1", proxy = "kk10", support = "spd_buffer",
      age_bp = 1000, value_transformed = 0.1
    )

  testthat::expect_error(
    prepare_h2_human_proxy_windows(
      data_profiles = tibble::tibble(profile_id = "a"),
      data_values = data_values
    ),
    regexp = "data_profiles"
  )
  testthat::expect_error(
    prepare_h2_human_proxy_windows(
      data_profiles = tibble::tibble(
        profile_id = "a", human_proxy = "events",
        age_window = "native", proxy_support = "spd_buffer"
      ),
      data_values = data_values
    ),
    regexp = "human_proxy"
  )
  testthat::expect_error(
    prepare_h2_human_proxy_windows(
      data_profiles = tibble::tibble(
        profile_id = "a", human_proxy = "kk10",
        age_window = "late", proxy_support = "spd_buffer"
      ),
      data_values = data_values
    ),
    regexp = "age_window"
  )
  testthat::expect_error(
    prepare_h2_human_proxy_windows(
      data_profiles = tibble::tibble(
        profile_id = "a", human_proxy = "kk10",
        age_window = "native", proxy_support = "spd_buffer"
      ),
      data_values = data_values,
      main_window = c(8000, 2000)
    ),
    regexp = "main_window"
  )
})

testthat::test_that("prepare_h2_human_proxy_windows() caps at the response", {
  data_profiles <-
    tibble::tibble(
      profile_id = "h2_kk10_native",
      human_proxy = "kk10",
      age_window = "native",
      proxy_support = "spd_buffer"
    )

  data_values <-
    tibble::tibble(
      dataset_id = "d1",
      proxy = "kk10",
      support = c("spd_buffer", "spd_buffer", "radius_50km"),
      age_bp = c(1000, 3000, 9000),
      value_transformed = c(0.1, NA, 0.2)
    )

  res <-
    prepare_h2_human_proxy_windows(
      data_profiles = data_profiles,
      data_values = data_values,
      response_window = c(500, 8500)
    )

  testthat::expect_identical(dplyr::pull(res, "window_id"), "1000_1000")
  testthat::expect_error(
    prepare_h2_human_proxy_windows(
      data_profiles = data_profiles,
      data_values = data_values,
      response_window = c(1500, 8500)
    ),
    regexp = "empty"
  )
})
