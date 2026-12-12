testthat::test_that("plot_spd_radius_spatial_comparison() builds panels", {
  data_all <-
    tidyr::expand_grid(
      dataset_id = c("a", "b"),
      radius_km = c(250L, 500L)
    ) |>
    dplyr::mutate(
      region = "Europe",
      signed_difference = c(-0.2, -0.1, 0.1, 0.2),
      zero_balance = c(-0.3, -0.1, 0.2, 0.4),
      signed_ranking = dplyr::if_else(
        .data[["signed_difference"]] > 0,
        "human",
        "climate"
      ),
      status = "estimated"
    )
  data_summary <-
    tibble::tibble(
      summary_level = c("region", "climatezone"),
      metric = "zero_balance",
      region = c("Europe", NA_character_),
      climatezone = c(NA_character_, "Temperate"),
      median_delta = c(0.1, -0.1),
      delta_q25 = c(0.05, -0.15),
      delta_q75 = c(0.15, -0.05)
    )

  result <-
    plot_spd_radius_spatial_comparison(data_all, data_summary)

  testthat::expect_s3_class(result, "patchwork")
  scale_values <- result[[1]]$scales$get_scales("fill")
  scale_delta <- result[[2]]$scales$get_scales("fill")
  scale_y <- result[[1]]$scales$get_scales("y")
  scale_x_delta <- result[[2]]$scales$get_scales("x")
  testthat::expect_s3_class(
    scale_values,
    "ScaleContinuous"
  )
  testthat::expect_s3_class(
    scale_delta,
    "ScaleContinuous"
  )
  testthat::expect_equal(scale_values$limits, c(-1, 1))
  testthat::expect_equal(scale_delta$limits, c(-1, 1))
  testthat::expect_equal(scale_values$breaks, c(-1, 0, 1))
  testthat::expect_equal(scale_delta$breaks, c(-1, 0, 1))
  testthat::expect_equal(scale_y$limits, c(-1, 1))
  testthat::expect_equal(scale_x_delta$limits, c(-1, 1))
  # Both radii are SPD estimates and therefore SPD squares: 250 km, the
  #    radius of the main SPD definition, is filled with the balance colour
  #    and 500 km is hollow. The summary of the change is also a square.
  #    get_scales() is a ggproto method, which is reached only with `$`.
  testthat::expect_null(result[[1]]$scales$get_scales("shape"))

  testthat::expect_null(result[[2]]$scales$get_scales("shape"))

  list_pairs_points <-
    ggplot2::ggplot_build(result[[1]])[["data"]] |>
    purrr::keep(~ "shape" %in% base::names(.x))

  testthat::expect_length(list_pairs_points, 2L)

  testthat::expect_true(
    purrr::every(
      list_pairs_points,
      ~ base::all(.x[["shape"]] == shapes_human_proxies[["spd"]])
    )
  )

  testthat::expect_false(base::any(list_pairs_points[[1]][["fill"]] == "white"))

  testthat::expect_true(base::all(list_pairs_points[[2]][["fill"]] == "white"))

  testthat::expect_true(
    base::all(list_pairs_points[[1]][["x"]] == 1L) &&
      base::all(list_pairs_points[[2]][["x"]] == 2L)
  )

  data_summary_points <-
    ggplot2::ggplot_build(result[[2]])[["data"]] |>
    purrr::keep(~ "shape" %in% base::names(.x)) |>
    purrr::pluck(1)

  testthat::expect_true(
    base::all(data_summary_points[["shape"]] == shapes_human_proxies[["spd"]])
  )

  testthat::expect_equal(
    result[[1]][["labels"]][["y"]],
    "Zero-truncated human-climate importance balance"
  )
})
