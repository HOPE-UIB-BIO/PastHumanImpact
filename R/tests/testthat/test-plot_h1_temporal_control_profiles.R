testthat::test_that(
  "plot_h1_temporal_control_profiles() separates profile calculations",
  {
    data_components <-
      tidyr::crossing(
        analysis = c("temporal_spd", "temporal_events"),
        region = c("North America", "Europe"),
        age = c(2000, 2500),
        predictor = c("human", "climate", "space")
      ) |>
      dplyr::mutate(
        model_profile = "human_climate_space",
        individual = seq(0.01, 0.24, length.out = dplyr::n())
      )

    data_unique_adjusted_r2 <-
      tidyr::crossing(
        analysis = c("temporal_spd", "temporal_events"),
        region = c("North America", "Europe"),
        age = c(2000, 2500),
        fraction = c("pure_human", "pure_climate", "pure_space")
      ) |>
      dplyr::mutate(
        adjusted_r_squared = seq(-0.02, 0.21, length.out = dplyr::n())
      )

    data_status <-
      tibble::tibble(
        analysis = "temporal_events",
        region = "Europe",
        age = 2500,
        status = "missing_predictor_group"
      )

    res <-
      plot_h1_temporal_control_profiles(
        data_components = data_components,
        data_unique_adjusted_r2 = data_unique_adjusted_r2,
        data_status = data_status
      )

    testthat::expect_named(
      res,
      c(
        "untruncated_hierarchical_contributions",
        "unique_adjusted_r2"
      )
    )

    testthat::expect_true(
      purrr::every(res, ~ inherits(.x, "ggplot"))
    )

    data_unique <-
      res[["unique_adjusted_r2"]][["data"]]

    testthat::expect_identical(
      levels(data_unique[["analysis_label"]]),
      c("SPD", "Events")
    )

    testthat::expect_identical(
      levels(data_unique[["region_label"]]),
      unname(region_labeller)
    )

    testthat::expect_identical(
      res[["untruncated_hierarchical_contributions"]][["labels"]][["x"]],
      "Age (cal ka BP)"
    )

    testthat::expect_identical(
      res[["unique_adjusted_r2"]][["labels"]][["y"]],
      "Explained variation\n(Unique adjusted R-squared)"
    )

    testthat::expect_identical(
      res[["unique_adjusted_r2"]][["labels"]][["x"]],
      "Age (cal ka BP)"
    )

    signed_layers <-
      res[["untruncated_hierarchical_contributions"]][["layers"]]
    testthat::expect_true(
      any(
        vapply(
          signed_layers,
          function(layer) inherits(layer[["geom"]], "GeomRect"),
          logical(1)
        )
      )
    )

    testthat::expect_true(
      any(
        vapply(
          signed_layers,
          function(layer) inherits(layer[["geom"]], "GeomText"),
          logical(1)
        )
      )
    )

    # Points of the SPD model are squares and points of the events model
    #    asterisks, in both plots; the colour legends show lines only.
    res |>
      purrr::walk(
        .f = ~ {
          plot_i <- .x

          list_point_layers <-
            plot_i[["layers"]] |>
            purrr::keep(~ base::inherits(.x[["geom"]], "GeomPoint"))

          testthat::expect_false(
            base::any(
              purrr::map_lgl(
                list_point_layers,
                ~ base::isTRUE(.x[["show.legend"]])
              )
            )
          )

          data_points <-
            ggplot2::ggplot_build(plot_i)[["data"]] |>
            purrr::keep(~ "shape" %in% base::names(.x)) |>
            purrr::pluck(1)

          testthat::expect_setequal(
            data_points[["shape"]],
            base::unname(shapes_human_proxies[c("spd", "events")])
          )
        }
      )
  }
)

testthat::test_that(
  "plot_h1_temporal_control_profiles() validates required columns",
  {
    testthat::expect_error(
      plot_h1_temporal_control_profiles(
        data_components = tibble::tibble(),
        data_unique_adjusted_r2 = tibble::tibble()
      ),
      "inputs are invalid"
    )
  }
)
