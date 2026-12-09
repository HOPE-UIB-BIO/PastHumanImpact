testthat::test_that(
  "prepare_spd_radius_proxy_values() returns square-root strict radii",
  {
    data_spd <-
      tibble::tibble(
        dataset_id = base::c("a", "a", "b", "b"),
        radius_km = base::c(250L, 500L, 250L, 500L),
        available = base::c(TRUE, TRUE, FALSE, TRUE),
        spd = base::list(
          tibble::tibble(
            age = base::c(2000, 2500, 3000),
            value = base::c(4, 9, 16)
          ),
          tibble::tibble(
            age = base::c(2000, 2500, 3000),
            value = base::c(1, 4, 9)
          ),
          tibble::tibble(
            age = base::c(2000, 2500, 3000),
            value = base::c(0, 0, 0)
          ),
          tibble::tibble(
            age = base::c(2000, 2500, 3000),
            value = base::c(25, 36, 49)
          )
        )
      )

    res <-
      prepare_spd_radius_proxy_values(
        data_spd_by_radius = data_spd,
        radius_km = base::c(250, 500),
        age_min = 2000,
        age_max = 2500,
        age_step = 500
      )

    testthat::expect_s3_class(res, "data.frame")
    testthat::expect_named(
      res,
      base::c(
        "dataset_id", "age_bp", "proxy", "support", "radius_km", "value",
        "value_transformed", "is_native_layer"
      )
    )
    testthat::expect_equal(base::nrow(res), 8L)
    testthat::expect_setequal(
      base::unique(dplyr::pull(res, "support")),
      base::c("radius_250km", "radius_500km")
    )

    res_a_250 <-
      res |>
      dplyr::filter(
        .data[["dataset_id"]] == "a",
        .data[["support"]] == "radius_250km"
      ) |>
      dplyr::arrange(.data[["age_bp"]])

    testthat::expect_equal(
      dplyr::pull(res_a_250, "value_transformed"),
      base::c(2, 3)
    )

    res_b <-
      res |>
      dplyr::filter(.data[["dataset_id"]] == "b") |>
      dplyr::arrange(.data[["support"]], .data[["age_bp"]])

    testthat::expect_true(
      base::all(
        base::is.na(
          dplyr::pull(
            dplyr::filter(res_b, .data[["support"]] == "radius_250km"),
            "value_transformed"
          )
        )
      )
    )
    testthat::expect_equal(
      dplyr::pull(
        dplyr::filter(res_b, .data[["support"]] == "radius_500km"),
        "value_transformed"
      ),
      base::c(5, 6)
    )
    testthat::expect_true(
      base::all(dplyr::pull(res, "proxy") == "spd")
    )
  }
)

testthat::test_that(
  "prepare_spd_radius_proxy_values() validates inputs",
  {
    data_spd <-
      tibble::tibble(
        dataset_id = "a",
        radius_km = 250L,
        available = TRUE,
        spd = base::list(tibble::tibble(age = 2000, value = 4))
      )

    testthat::expect_error(
      prepare_spd_radius_proxy_values(
        data_spd_by_radius = data_spd,
        radius_km = 500
      ),
      regexp = "contract"
    )
    testthat::expect_error(
      prepare_spd_radius_proxy_values(
        data_spd_by_radius = dplyr::select(data_spd, -"available"),
        radius_km = 250
      ),
      regexp = "contract"
    )
    testthat::expect_error(
      prepare_spd_radius_proxy_values(
        data_spd_by_radius = data_spd,
        radius_km = 250,
        age_min = 3000,
        age_max = 2000
      ),
      regexp = "contract"
    )
  }
)
