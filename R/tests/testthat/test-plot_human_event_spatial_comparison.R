testthat::test_that(
  "plot_human_event_spatial_comparison() validates inputs",
  {
    testthat::expect_error(
      plot_human_event_spatial_comparison(data.frame(), data.frame()),
      "contract"
    )
  }
)

testthat::test_that(
  "plot_human_event_spatial_comparison() uses the proxy shapes",
  {
    data_all_available <-
      tidyr::expand_grid(
        dataset_id = c("a", "b"),
        proxy_variant = c("spd", "spd_events", "events")
      ) |>
      dplyr::mutate(
        cohort = "as_coded",
        region = "Europe",
        status = "estimated",
        zero_balance = c(-0.5, -0.4, -0.3, 0.1, 0.2, 0.3)
      )

    data_summary <-
      tibble::tibble(
        cohort = "as_coded",
        summary_level = "continent",
        region = "Europe",
        metric = "zero_balance",
        contrast = c("spd_events_minus_spd", "events_minus_spd"),
        median = c(0.1, 0.2),
        lower_quartile = c(0, 0.1),
        upper_quartile = c(0.2, 0.3)
      )

    result <-
      plot_human_event_spatial_comparison(
        data_all_available = data_all_available,
        data_summary = data_summary
      )

    data_points <-
      select_point_layer_data(result[[1]])

    data_contrast_points <-
      select_point_layer_data(result[[2]])

    # Each model is drawn with the shape of its proxy: SPD square, combined
    #    square with a cross, events asterisk. A contrast with SPD takes the
    #    shape of the proxy that replaces SPD.
    testthat::expect_setequal(
      dplyr::pull(data_points, "shape"),
      base::unname(shapes_human_proxies[c("spd", "spd_events", "events")])
    )

    testthat::expect_setequal(
      dplyr::pull(data_contrast_points, "shape"),
      base::unname(shapes_human_proxies[c("spd_events", "events")])
    )

    # Every proxy takes the balance as colour: the square as fill and
    #    outline, the line shapes as line colour.
    testthat::expect_identical(data_points[["colour"]], data_points[["fill"]])

    testthat::expect_gt(
      dplyr::n_distinct(
        data_points[["colour"]][
          data_points[["shape"]] == shapes_human_proxies[["events"]]
        ]
      ),
      1
    )

    # The proxy legend shows grey shapes; only the SPD key is filled.
    list_override <-
      result[[1]][["guides"]][["guides"]][["shape"]][["params"]][[
        "override.aes"
      ]]

    testthat::expect_identical(list_override[["fill"]], c(common_gray, NA, NA))

    testthat::expect_identical(list_override[["colour"]], common_gray)
  }
)
