testthat::test_that(
  "plot_human_event_temporal_split_comparison() validates inputs",
  {
    testthat::expect_error(
      plot_human_event_temporal_split_comparison(
        data.frame(),
        data.frame(),
        data.frame()
      ),
      "contract"
    )
  }
)
testthat::test_that(
  "plot_human_event_temporal_split_comparison() uses the proxy shapes",
  {
    data_all_available <-
      tidyr::expand_grid(
        proxy_variant = c("spd", "spd_events", "events"),
        age = c(2000, 2500)
      ) |>
      dplyr::mutate(
        cohort = "as_coded",
        region = "Europe",
        status = "spatial_model_estimated",
        zero_allocation_human = 0.3
      )
    data_event_extension <-
      tibble::tibble(
        cohort = "as_coded",
        proxy_variant = "events",
        region = "Europe",
        age = 1500,
        status = "spatial_model_estimated",
        zero_allocation_human = 0.4
      )
    data_matched <-
      tibble::tibble(
        cohort = "as_coded",
        region = "Europe",
        age = c(2000, 2500),
        three_way_estimable = TRUE,
        zero_allocation_human__spd_events_minus_spd = c(0.01, 0.02),
        zero_allocation_human__events_minus_spd = c(-0.1, -0.05)
      )

    result <-
      plot_human_event_temporal_split_comparison(
        data_all_available = data_all_available,
        data_event_extension = data_event_extension,
        data_matched = data_matched
      )

    get_point_shapes <- function(plot) {
      res <-
        ggplot2::ggplot_build(plot)[["data"]] |>
        purrr::keep(~ "shape" %in% names(.x)) |>
        purrr::pluck(1) |>
        dplyr::pull("shape")

      return(res)
    }

    # Each model has the shape of its proxy; a contrast with SPD takes the
    #    shape of the proxy that replaces SPD.
    testthat::expect_setequal(
      get_point_shapes(result[["profiles"]]),
      unname(shapes_human_proxies[c("spd", "spd_events", "events")])
    )
    testthat::expect_setequal(
      get_point_shapes(result[["changes"]]),
      unname(shapes_human_proxies[c("spd_events", "events")])
    )

    # The legend key of SPD is filled like its points; the other keys stay
    #    hollow.
    testthat::expect_identical(
      result[["profiles"]][["guides"]][["guides"]][["shape"]][["params"]][[
        "override.aes"
      ]][["fill"]],
      c(common_gray, NA, NA)
    )
  }
)
