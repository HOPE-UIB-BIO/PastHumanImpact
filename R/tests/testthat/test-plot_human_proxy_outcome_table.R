testthat::test_that(
  "plot_human_proxy_outcome_table() draws one panel per scale and window",
  {
    data_summary <-
      tidyr::expand_grid(
        analysis = c("spatial_h1", "temporal_h1"),
        human_proxy = c("spd", "kk10", "hyde_3_5_population"),
        gridded_support = c("spd_buffer", "radius_50km"),
        age_window = c("common_cohort", "native"),
        record_set = c("shared_records", "all_records")
      ) |>
      dplyr::mutate(
        estimate = dplyr::if_else(
          .data[["human_proxy"]] == "kk10",
          0.05,
          -0.3
        ),
        lwr_95 = .data[["estimate"]] - 0.04,
        upr_95 = .data[["estimate"]] + 0.04,
        outcome_class = dplyr::if_else(
          .data[["human_proxy"]] == "kk10",
          "human",
          "climate"
        ),
        class_changes_between_profiles =
          .data[["human_proxy"]] == "kk10" &
            .data[["record_set"]] == "shared_records"
      )

    res <-
      plot_human_proxy_outcome_table(data_summary = data_summary)

    data_built <-
      ggplot2::ggplot_build(res)

    testthat::expect_s3_class(res, "ggplot")
    testthat::expect_equal(base::nrow(data_built[["layout"]][["layout"]]), 4L)
    testthat::expect_equal(base::nrow(res[["data"]]), 32L)
    testthat::expect_false(
      "hyde_3_5_population" %in% dplyr::pull(res[["data"]], "human_proxy")
    )

    data_points <-
      data_built[["data"]] |>
      purrr::keep(.p = ~ "shape" %in% base::names(.x)) |>
      purrr::pluck(1)

    testthat::expect_setequal(
      base::unique(dplyr::pull(data_points, "colour")),
      c(palette_predictors[["human"]], palette_predictors[["climate"]])
    )

    data_flags <-
      data_built[["data"]] |>
      purrr::keep(.p = ~ "label" %in% base::names(.x)) |>
      purrr::pluck(1)

    testthat::expect_equal(base::nrow(data_flags), 8L)

    # Analyses are labelled on the left and proxies on the right, as in the
    #    other human-proxy figures.
    testthat::expect_identical(
      purrr::pluck(res, "facet", "params", "switch"),
      "y"
    )

    list_theme <-
      ggplot2::theme_get() +
      res[["theme"]]

    testthat::expect_identical(
      purrr::pluck(list_theme, "strip.placement"),
      "outside"
    )

    testthat::expect_identical(
      res[["scales"]][["get_scales"]]("y")[["position"]],
      "right"
    )
  }
)

testthat::test_that(
  "plot_human_proxy_outcome_table() marks proxy, record set, and support",
  {
    data_summary <-
      tidyr::expand_grid(
        analysis = "spatial_h1",
        human_proxy = c("spd", "kk10"),
        gridded_support = c("spd_buffer", "radius_50km"),
        age_window = "native",
        record_set = c("shared_records", "all_records")
      ) |>
      dplyr::mutate(
        estimate = -0.3,
        lwr_95 = -0.35,
        upr_95 = -0.25,
        outcome_class = "climate",
        class_changes_between_profiles = FALSE
      )

    res <-
      plot_human_proxy_outcome_table(data_summary = data_summary)

    int_points <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomPoint")
      )

    int_intervals <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomLinerange")
      )

    data_points <-
      ggplot2::layer_data(res, i = int_points)

    data_intervals <-
      ggplot2::layer_data(res, i = int_intervals)

    # The proxy sets the shape; no proxy is drawn as a circle or triangle of
    #    another meaning.
    testthat::expect_setequal(
      base::unique(dplyr::pull(data_points, "shape")),
      base::unname(shapes_human_proxies[c("spd", "kk10")])
    )

    # All records of a run are hollow; records shared by the three proxies
    #    are filled.
    testthat::expect_equal(
      base::sum(dplyr::pull(data_points, "fill") == "white"),
      4L
    )

    # The 50 km radius support has a dashed interval.
    testthat::expect_equal(
      base::sort(base::table(dplyr::pull(data_intervals, "linetype"))),
      base::sort(
        base::table(c(base::rep("solid", 4L), base::rep("dashed", 4L)))
      )
    )

    data_single <-
      data_summary |>
      dplyr::filter(
        .data[["human_proxy"]] == "kk10",
        .data[["gridded_support"]] == "radius_50km",
        .data[["record_set"]] == "all_records"
      )

    res_single <-
      plot_human_proxy_outcome_table(data_summary = data_single)

    data_point_single <-
      ggplot2::layer_data(res_single, i = int_points)

    testthat::expect_equal(
      dplyr::pull(data_point_single, "shape"),
      base::unname(shapes_human_proxies[["kk10"]])
    )

    testthat::expect_equal(dplyr::pull(data_point_single, "fill"), "white")

    data_interval_single <-
      ggplot2::layer_data(res_single, i = int_intervals)

    testthat::expect_equal(
      dplyr::pull(data_interval_single, "linetype"),
      "dashed"
    )
  }
)

testthat::test_that(
  "plot_human_proxy_outcome_table() shows no clear dominance in grey",
  {
    data_summary <-
      tibble::tibble(
        analysis = "spatial_h1",
        human_proxy = "spd",
        gridded_support = "spd_buffer",
        age_window = "native",
        record_set = "all_records",
        estimate = 0.01,
        lwr_95 = -0.02,
        upr_95 = 0.04,
        outcome_class = "no_clear_dominance",
        class_changes_between_profiles = FALSE
      )

    data_built <-
      plot_human_proxy_outcome_table(data_summary = data_summary) |>
      ggplot2::ggplot_build()

    data_points <-
      data_built[["data"]] |>
      purrr::keep(.p = ~ "shape" %in% base::names(.x)) |>
      purrr::pluck(1)

    testthat::expect_equal(dplyr::pull(data_points, "colour"), common_gray)

    res_scale <-
      plot_human_proxy_outcome_table(data_summary = data_summary)

    testthat::expect_equal(
      res_scale[["scales"]][["get_scales"]]("colour")[["labels"]],
      c("Human", "Mixed", "Climate")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_outcome_table() takes the window from its caller",
  {
    data_summary <-
      tibble::tibble(
        analysis = "spatial_h1",
        human_proxy = "spd",
        gridded_support = "spd_buffer",
        age_window = c("common_cohort", "native"),
        record_set = c("shared_records", "all_records"),
        estimate = -0.3,
        lwr_95 = -0.35,
        upr_95 = -0.25,
        outcome_class = "climate",
        class_changes_between_profiles = FALSE
      )

    res_default <-
      plot_human_proxy_outcome_table(data_summary = data_summary)

    res_window <-
      plot_human_proxy_outcome_table(
        data_summary = data_summary,
        window_labels = c(
          native = "Native window of each proxy",
          common_cohort = "Common cohort, 1.0-9.0 ka"
        )
      )

    # The default names no ages, so that no typed window can go stale.
    testthat::expect_identical(
      base::levels(dplyr::pull(res_default[["data"]], "window_label")),
      c("Native window of each proxy", "Common cohort")
    )

    testthat::expect_identical(
      base::levels(dplyr::pull(res_window[["data"]], "window_label")),
      c("Native window of each proxy", "Common cohort, 1.0-9.0 ka")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_outcome_table() validates its inputs",
  {
    testthat::expect_error(
      plot_human_proxy_outcome_table(
        data_summary = tibble::tibble(analysis = "spatial_h1")
      ),
      regexp = "Outcome-table plot inputs"
    )

    testthat::expect_error(
      plot_human_proxy_outcome_table(
        data_summary = tibble::tibble(
          analysis = "spatial_h1",
          human_proxy = "events",
          gridded_support = "spd_buffer",
          age_window = "native",
          record_set = "all_records",
          estimate = 0.1,
          lwr_95 = 0,
          upr_95 = 0.2,
          outcome_class = "human",
          class_changes_between_profiles = FALSE
        )
      ),
      regexp = "Outcome-table plot inputs"
    )
  }
)
