testthat::test_that("summarise_human_proxy_group_variation() flags constants", {
  data_values <-
    tidyr::expand_grid(
      dataset_id = c("d1", "d2", "d3"),
      age_bp = c(1000, 2000, 3000),
      proxy = c("hyde_3_5_land_use", "kk10"),
      support = c("spd_buffer", "radius_50km")
    ) |>
    dplyr::mutate(
      value_transformed = dplyr::case_when(
        .data[["proxy"]] == "hyde_3_5_land_use" &
          .data[["dataset_id"]] %in% c("d1", "d2") ~ 0,
        .data[["proxy"]] == "hyde_3_5_land_use" &
          .data[["age_bp"]] == 1000 ~ 0,
        .default = .data[["age_bp"]] / 10000
      )
    )

  data_record_groups <-
    tibble::tibble(
      dataset_id = c("d1", "d2", "d3"),
      region = c("Europe", "Europe", "Asia"),
      climatezone = c("Polar", "Polar", "Arid")
    )

  data_windows <-
    tibble::tibble(
      human_proxy = c("hyde_3_5_land_use", "hyde_3_5_land_use", "kk10"),
      window_id = c("2000_3000", "1000_1000", "2000_3000"),
      age_from = c(2000, 1000, 2000),
      age_to = c(3000, 1000, 3000)
    )

  res <-
    summarise_human_proxy_group_variation(
      data_values = data_values,
      data_record_groups = data_record_groups,
      data_windows = data_windows
    )

  data_hyde <-
    res |>
    dplyr::filter(
      .data[["human_proxy"]] == "hyde_3_5_land_use",
      .data[["window_id"]] == "2000_3000"
    ) |>
    dplyr::arrange(.data[["region"]])

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c(
      "human_proxy", "window_id", "region", "climatezone", "n_records",
      "n_values", "n_distinct_values", "is_constant"
    )
  )
  testthat::expect_identical(base::nrow(res), 6L)
  testthat::expect_identical(
    dplyr::pull(data_hyde, "is_constant"),
    c(FALSE, TRUE)
  )
  testthat::expect_identical(dplyr::pull(data_hyde, "n_values"), c(2L, 4L))
  testthat::expect_true(
    base::all(
      res |>
        dplyr::filter(.data[["window_id"]] == "1000_1000") |>
        dplyr::pull("is_constant")
    )
  )
})

testthat::test_that("summarise_human_proxy_group_variation() drops no-SPD", {
  data_values <-
    tidyr::expand_grid(
      dataset_id = c("d1", "d2"),
      age_bp = c(2000, 2500),
      proxy = "spd",
      support = "spd_buffer"
    ) |>
    dplyr::mutate(
      value_transformed = c(0, 0, 0.2, 0.2)
    )

  res <-
    summarise_human_proxy_group_variation(
      data_values = data_values,
      data_record_groups = tibble::tibble(
        dataset_id = c("d1", "d2"),
        region = "Europe",
        climatezone = "Polar"
      ),
      data_windows = tibble::tibble(
        human_proxy = "spd",
        window_id = "2000_2500",
        age_from = 2000,
        age_to = 2500
      ),
      data_spd_unavailable = tibble::tibble(dataset_id = "d1")
    )

  testthat::expect_identical(dplyr::pull(res, "n_records"), 1L)
  testthat::expect_true(dplyr::pull(res, "is_constant"))
})

testthat::test_that("summarise_human_proxy_group_variation() validates", {
  testthat::expect_error(
    summarise_human_proxy_group_variation(
      data_values = tibble::tibble(dataset_id = "d1"),
      data_record_groups = tibble::tibble(
        dataset_id = "d1", region = "r", climatezone = "c"
      ),
      data_windows = tibble::tibble(
        human_proxy = "kk10", window_id = "w", age_from = 1, age_to = 2
      )
    ),
    regexp = "data_values"
  )
  testthat::expect_error(
    summarise_human_proxy_group_variation(
      data_values = tibble::tibble(
        dataset_id = "d1", age_bp = 1, proxy = "kk10",
        support = "spd_buffer", value_transformed = 1
      ),
      data_record_groups = tibble::tibble(dataset_id = "d1"),
      data_windows = tibble::tibble(
        human_proxy = "kk10", window_id = "w", age_from = 1, age_to = 2
      )
    ),
    regexp = "data_record_groups"
  )
  testthat::expect_error(
    summarise_human_proxy_group_variation(
      data_values = tibble::tibble(
        dataset_id = "d1", age_bp = 1, proxy = "kk10",
        support = "spd_buffer", value_transformed = 1
      ),
      data_record_groups = tibble::tibble(
        dataset_id = "d1", region = "r", climatezone = "c"
      ),
      data_windows = tibble::tibble(human_proxy = "kk10")
    ),
    regexp = "data_windows"
  )
})
