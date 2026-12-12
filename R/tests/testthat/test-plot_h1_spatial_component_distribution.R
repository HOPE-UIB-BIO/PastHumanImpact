testthat::test_that(
  "plot_h1_spatial_component_distribution() uses one continuous scale",
  {
    values <-
      tibble::tibble(
        dataset_id = 1:8,
        analysis = "spatial_spd",
        region = rep(c("Europe", "Asia"), each = 4),
        climatezone = rep(c("Temperate_no_dry_season", "Arid"), 4),
        long = c(10, 12, 14, 16, 80, 82, 84, 86),
        lat = c(50, 52, 54, 56, 40, 42, 44, 46),
        measure = "untruncated_hierarchical_contribution",
        component = "human",
        value = seq(-0.2, 0.5, length.out = 8)
      )

    koppen <-
      tibble::tibble(
        x = c(0, 1),
        y = c(0, 1),
        climatezone = factor(
          c("Temperate_no_dry_season", "Arid")
        )
      )

    result <-
      plot_h1_spatial_component_distribution(
        data_values = values,
        data_geo_koppen = koppen,
        component_colour = palette_predictors[["human"]],
        value_limits = c(-0.2, 0.5),
        value_breaks = c(-0.2, 0, 0.2, 0.4),
        y_axis_title = paste0(
          "Relative importance\n",
          "(Untruncated signed hierarchical contribution)"
        ),
        legend_title = "Human"
      )

    testthat::expect_named(
      result,
      c(
        "plot",
        "statistical_plot",
        "record_values",
        "climatezone_values",
        "region_values",
        "density_values"
      )
    )
    testthat::expect_s3_class(result[["plot"]], "ggplot")
    testthat::expect_equal(nrow(result[["record_values"]]), 8L)
    testthat::expect_equal(
      result[["climatezone_values"]] |>
        dplyr::slice_min(abs(.data[["value"]]), n = 1) |>
        dplyr::pull(.data[["summary_colour"]]),
      "#F2F2F2"
    )

    # The pooled region estimates are summaries of the SPD model: one layer
    #    of SPD squares filled with the component value.
    list_point_layers <-
      result[["statistical_plot"]][["layers"]] |>
      purrr::keep(~ base::inherits(.x[["geom"]], "GeomPoint"))

    testthat::expect_length(list_point_layers, 1L)

    testthat::expect_identical(
      list_point_layers[[1]][["aes_params"]][["shape"]],
      shapes_human_proxies[["spd"]]
    )

    testthat::expect_true(
      "fill" %in% base::names(list_point_layers[[1]][["mapping"]])
    )

    # For the events model the pooled points are asterisks in the value
    #    colour.
    result_events <-
      plot_h1_spatial_component_distribution(
        data_values = values,
        data_geo_koppen = koppen,
        component_colour = palette_predictors[["human"]],
        value_limits = c(-0.2, 0.5),
        value_breaks = c(-0.2, 0, 0.2, 0.4),
        y_axis_title = "Relative importance\n(Untruncated)",
        legend_title = "Human",
        point_shape = shapes_human_proxies[["events"]]
      )

    point_layer_events <-
      result_events[["statistical_plot"]][["layers"]] |>
      purrr::keep(~ base::inherits(.x[["geom"]], "GeomPoint")) |>
      purrr::pluck(1)

    testthat::expect_identical(
      point_layer_events[["aes_params"]][["shape"]],
      shapes_human_proxies[["events"]]
    )

    testthat::expect_true(
      "colour" %in% base::names(point_layer_events[["mapping"]])
    )
  }
)
