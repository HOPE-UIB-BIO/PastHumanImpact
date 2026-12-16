testthat::test_that(
  "plot_spatial_leave_out() keeps overall leave-out rows with labels",
  {
    data_sensitivity <-
      tibble::tibble(
        sensitivity_type = c(
          "unthinned",
          "thinning",
          "leave_region_out",
          "leave_climatezone_out",
          "leave_region_out"
        ),
        aggregation_level = c(
          "overall",
          "overall",
          "overall",
          "overall",
          "region"
        ),
        profile = c(
          "signed",
          "signed",
          "signed",
          "zero_truncated",
          "signed"
        ),
        importance_balance = c(-0.4, -0.3, -0.2, -0.1, 0.5),
        distance_km = c(NA, 250, NA, NA, NA),
        omitted_group = c(
          NA,
          NA,
          "Latin America",
          "Temperate",
          "Europe"
        )
      )

    result <-
      plot_spatial_leave_out(
        data_sensitivity = data_sensitivity
      )

    testthat::expect_s3_class(result, "ggplot")

    data_leave_out <-
      result[["data"]]

    testthat::expect_equal(nrow(data_leave_out), 2L)

    testthat::expect_setequal(
      as.character(data_leave_out[["omitted_group_label"]]),
      c("Central & South America", "Temperate")
    )

    testthat::expect_setequal(
      as.character(data_leave_out[["sensitivity_label"]]),
      c("Continental group omitted", "Region omitted")
    )

    testthat::expect_identical(
      levels(data_leave_out[["omitted_group_label"]]),
      rev(c(
        unname(region_labeller),
        data_climate_zones[["climatezone_label"]]
      ))
    )

    testthat::expect_identical(
      levels(data_leave_out[["profile_label"]]),
      c(
        "Untruncated signed contribution",
        "Zero-truncated importance balance"
      )
    )

    # Both profiles are SPD estimates, so both are SPD squares: the
    #    zero-truncated main profile filled and the untruncated one hollow.
    point_layer <-
      result[["layers"]] |>
      purrr::keep(~ base::inherits(.x[["geom"]], "GeomPoint")) |>
      purrr::pluck(1)

    testthat::expect_identical(
      point_layer[["aes_params"]][["shape"]],
      shapes_human_proxies[["spd"]]
    )

    data_points <-
      ggplot2::ggplot_build(result)[["data"]] |>
      purrr::keep(~ "shape" %in% base::names(.x)) |>
      purrr::pluck(1)

    testthat::expect_setequal(data_points[["fill"]], c("white", common_gray))
  }
)

testthat::test_that(
  "plot_spatial_leave_out() validates the sensitivity table",
  {
    testthat::expect_error(
      plot_spatial_leave_out(
        data_sensitivity = tibble::tibble()
      ),
      "do not satisfy"
    )
  }
)
