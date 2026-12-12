build_outcome_overview_fixture <- function() {
  res <-
    tidyr::expand_grid(
      analysis = c("spatial_h1", "temporal_h1", "h2"),
      human_proxy = c("spd", "kk10", "hyde_3_5_land_use"),
      age_window = c("common_cohort", "native")
    ) |>
    dplyr::mutate(
      estimate = base::seq(from = -0.5, to = 0.35, length.out = 18L),
      lwr_95 = .data[["estimate"]] - 0.1,
      upr_95 = .data[["estimate"]] + 0.1,
      outcome_class = dplyr::case_when(
        .data[["lwr_95"]] > 0 ~ "human",
        .data[["upr_95"]] < 0 ~ "climate",
        .default = "no_clear_dominance"
      ),
      flag_text = dplyr::if_else(
        .data[["human_proxy"]] == "kk10" &
          .data[["age_window"]] == "native",
        "P, R",
        ""
      )
    )

  return(res)
}

testthat::test_that(
  "plot_human_proxy_outcome_overview() nests proxies within analyses",
  {
    res <-
      plot_human_proxy_outcome_overview(
        data_outcomes = build_outcome_overview_fixture()
      )

    testthat::expect_s3_class(res, "ggplot")

    data_layout <-
      ggplot2::ggplot_build(res)[["layout"]][["layout"]]

    # 3 analysis rows x 2 window columns
    testthat::expect_equal(base::nrow(data_layout), 6L)

    testthat::expect_equal(
      base::as.character(
        dplyr::pull(
          dplyr::filter(data_layout, .data[["COL"]] == 1L),
          "analysis_label"
        )
      ),
      c("Spatial H1", "Temporal H1", "H2")
    )

    testthat::expect_equal(
      base::as.character(
        dplyr::pull(
          dplyr::filter(data_layout, .data[["ROW"]] == 1L),
          "window_label"
        )
      ),
      c("Common cohort (main)", "Native window (extension)")
    )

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

    # The proxy labels are on the right, so the left holds only the groups.
    testthat::expect_identical(
      res[["scales"]][["get_scales"]]("y")[["position"]],
      "right"
    )

    # The first proxy is drawn on top, so it is the last level.
    testthat::expect_equal(
      base::levels(dplyr::pull(res[["data"]], "proxy_label")),
      c("HYDE 3.5 land use", "KK10 land use", "SPD")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_outcome_overview() colours cells by outcome class",
  {
    data_outcomes <-
      build_outcome_overview_fixture()

    res <-
      plot_human_proxy_outcome_overview(data_outcomes = data_outcomes)

    data_points <-
      ggplot2::layer_data(res, i = 3L)

    testthat::expect_equal(base::nrow(data_points), 18L)

    vec_expected <-
      c(
        human = palette_predictors[["human"]],
        no_clear_dominance = common_gray,
        climate = palette_predictors[["climate"]]
      )[dplyr::pull(res[["data"]], "outcome_class") |> base::as.character()]

    testthat::expect_equal(
      base::toupper(dplyr::pull(data_points, "colour")),
      base::toupper(base::unname(vec_expected))
    )

    testthat::expect_equal(
      res[["scales"]][["get_scales"]]("colour")[["labels"]],
      c("Human", "No clear dominance", "Climate")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_outcome_overview() gives each proxy its point shape",
  {
    res <-
      plot_human_proxy_outcome_overview(
        data_outcomes = build_outcome_overview_fixture()
      )

    data_points <-
      ggplot2::layer_data(res, i = 3L)

    vec_proxy <-
      base::as.character(dplyr::pull(res[["data"]], "human_proxy"))

    testthat::expect_equal(
      dplyr::pull(data_points, "shape"),
      base::unname(shapes_human_proxies[vec_proxy])
    )

    testthat::expect_equal(
      base::toupper(dplyr::pull(data_points, "fill")),
      base::toupper(dplyr::pull(data_points, "colour"))
    )

    # The colour legend shows interval lines, not point shapes.
    testthat::expect_false(res[["layers"]][[3L]][["show.legend"]])

    testthat::expect_error(
      plot_human_proxy_outcome_overview(
        data_outcomes = build_outcome_overview_fixture(),
        proxy_shapes = c(spd = 22)
      ),
      regexp = "proxy_shapes"
    )
  }
)

testthat::test_that(
  "plot_human_proxy_outcome_overview() prints flags right of intervals",
  {
    res <-
      plot_human_proxy_outcome_overview(
        data_outcomes = build_outcome_overview_fixture()
      )

    data_text <-
      ggplot2::layer_data(res, i = 4L)

    # Only the three flagged cells get a label.
    testthat::expect_equal(base::nrow(data_text), 3L)

    testthat::expect_equal(
      base::unique(dplyr::pull(data_text, "label")),
      "P, R"
    )

    data_flagged <-
      res[["data"]] |>
      dplyr::filter(.data[["flag_text"]] != "")

    testthat::expect_true(
      base::all(
        base::sort(dplyr::pull(data_text, "x")) >
          base::sort(dplyr::pull(data_flagged, "upr_95"))
      )
    )
  }
)

testthat::test_that(
  "plot_human_proxy_outcome_overview() keeps only the labelled cells",
  {
    res <-
      plot_human_proxy_outcome_overview(
        data_outcomes = build_outcome_overview_fixture(),
        analysis_labels = c(h2 = "H2"),
        proxy_labels = c(spd = "SPD")
      )

    testthat::expect_equal(base::nrow(res[["data"]]), 2L)
  }
)

testthat::test_that(
  "plot_human_proxy_outcome_overview() validates its inputs",
  {
    data_outcomes <-
      build_outcome_overview_fixture()

    testthat::expect_error(
      plot_human_proxy_outcome_overview(
        data_outcomes = base::as.list(data_outcomes)
      ),
      regexp = "data frame"
    )

    testthat::expect_error(
      plot_human_proxy_outcome_overview(
        data_outcomes = dplyr::select(data_outcomes, -"flag_text")
      ),
      regexp = "flag_text"
    )

    testthat::expect_error(
      plot_human_proxy_outcome_overview(
        data_outcomes = dplyr::mutate(
          data_outcomes,
          outcome_class = "unknown"
        )
      ),
      regexp = "outcome_class"
    )

    testthat::expect_error(
      plot_human_proxy_outcome_overview(
        data_outcomes = dplyr::mutate(data_outcomes, flag_text = 1)
      ),
      regexp = "flag_text"
    )

    testthat::expect_error(
      plot_human_proxy_outcome_overview(
        data_outcomes = dplyr::mutate(data_outcomes, upr_95 = "high")
      ),
      regexp = "numeric"
    )

    testthat::expect_error(
      plot_human_proxy_outcome_overview(
        data_outcomes = dplyr::bind_rows(
          data_outcomes,
          dplyr::slice(data_outcomes, 1L)
        )
      ),
      regexp = "one row"
    )

    testthat::expect_error(
      plot_human_proxy_outcome_overview(
        data_outcomes = data_outcomes,
        proxy_labels = "SPD"
      ),
      regexp = "labels"
    )

    testthat::expect_error(
      plot_human_proxy_outcome_overview(
        data_outcomes = data_outcomes,
        x_label = c("a", "b")
      ),
      regexp = "x_label"
    )
  }
)
