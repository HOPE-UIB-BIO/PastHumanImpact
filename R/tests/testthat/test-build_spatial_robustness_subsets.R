testthat::test_that(
  "build_spatial_robustness_subsets() lists every subset",
  {
    data_records <-
      tibble::tibble(
        model_id = base::c("m1", "m2", "m3", "m4"),
        region = base::c("A", "A", "B", "B"),
        climatezone = base::c("cold", "warm", "cold", "warm")
      )

    data_thinning <-
      tibble::tibble(
        model_id = base::c("m1", "m3", "m2", "m4"),
        distance_km = base::c(250, 250, 250, 500),
        repetition = base::c(1L, 1L, 2L, 1L)
      )

    res <-
      build_spatial_robustness_subsets(
        data_records = data_records,
        data_thinning = data_thinning
      )

    testthat::expect_named(
      res,
      base::c(
        "subset_id", "check", "distance_km", "repetition", "omitted_group",
        "model_id"
      )
    )

    data_counts <-
      res |>
      dplyr::count(.data[["subset_id"]])

    testthat::expect_setequal(
      dplyr::pull(data_counts, "subset_id"),
      base::c(
        "all_records", "thinning__250km__001", "thinning__250km__002",
        "thinning__500km__001", "leave_region_out__A",
        "leave_region_out__B", "leave_climatezone_out__cold",
        "leave_climatezone_out__warm"
      )
    )
    testthat::expect_equal(
      dplyr::pull(
        dplyr::filter(res, .data[["subset_id"]] == "all_records"),
        "model_id"
      ),
      base::c("m1", "m2", "m3", "m4")
    )
    testthat::expect_equal(
      dplyr::pull(
        dplyr::filter(res, .data[["subset_id"]] == "leave_region_out__A"),
        "model_id"
      ),
      base::c("m3", "m4")
    )
    testthat::expect_equal(
      dplyr::pull(
        dplyr::filter(
          res,
          .data[["subset_id"]] == "leave_climatezone_out__cold"
        ),
        "omitted_group"
      ),
      base::c("cold", "cold")
    )
    testthat::expect_equal(
      dplyr::pull(
        dplyr::filter(res, .data[["subset_id"]] == "thinning__250km__001"),
        "model_id"
      ),
      base::c("m1", "m3")
    )
  }
)

testthat::test_that(
  "build_spatial_robustness_subsets() validates inputs",
  {
    data_records <-
      tibble::tibble(model_id = "m1", region = "A", climatezone = "cold")

    testthat::expect_error(
      build_spatial_robustness_subsets(
        data_records = data_records,
        data_thinning = tibble::tibble(
          model_id = "m9",
          distance_km = 250,
          repetition = 1L
        )
      ),
      regexp = "contract"
    )
    testthat::expect_error(
      build_spatial_robustness_subsets(
        data_records = dplyr::select(data_records, -"region"),
        data_thinning = tibble::tibble(
          model_id = "m1",
          distance_km = 250,
          repetition = 1L
        )
      ),
      regexp = "contract"
    )
  }
)
