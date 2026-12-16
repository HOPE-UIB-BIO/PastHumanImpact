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
      c("Native window (main)", "Common cohort (check)")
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
      c("Land use (HYDE)", "Land use (KK10)", "Human presence (SPD)")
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
      c("Human", "Mixed", "Climate")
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
  "plot_human_proxy_outcome_overview() draws the unit balances as ridges",
  {
    data_outcomes <-
      build_outcome_overview_fixture()

    base::set.seed(900723)

    data_unit_balances <-
      data_outcomes |>
      dplyr::select(
        dplyr::all_of(c("analysis", "human_proxy", "age_window"))
      ) |>
      tidyr::expand_grid(unit = base::seq_len(20L)) |>
      dplyr::mutate(
        balance = stats::runif(n = dplyr::n(), min = -0.8, max = 0.6)
      )

    res_plain <-
      plot_human_proxy_outcome_overview(data_outcomes = data_outcomes)

    res <-
      plot_human_proxy_outcome_overview(
        data_outcomes = data_outcomes,
        data_unit_balances = data_unit_balances
      )

    vec_is_ridge <-
      purrr::map_lgl(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomDensityRidges")
      )

    testthat::expect_equal(base::sum(vec_is_ridge), 1L)

    testthat::expect_false(
      base::any(
        purrr::map_lgl(
          res_plain[["layers"]],
          ~ base::inherits(.x[["geom"]], "GeomDensityRidges")
        )
      )
    )

    data_ridges <-
      ggplot2::layer_data(res, i = base::which(vec_is_ridge))

    # One ridge per cell, all within the possible range of a balance.
    testthat::expect_equal(
      dplyr::n_distinct(
        dplyr::select(data_ridges, dplyr::all_of(c("PANEL", "group")))
      ),
      18L
    )

    testthat::expect_true(
      base::all(dplyr::pull(data_ridges, "x") >= -1) &&
        base::all(dplyr::pull(data_ridges, "x") <= 1)
    )

    testthat::expect_error(
      plot_human_proxy_outcome_overview(
        data_outcomes = data_outcomes,
        data_unit_balances = dplyr::mutate(data_unit_balances, balance = 2)
      ),
      regexp = "data_unit_balances"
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

testthat::test_that(
  "plot_human_proxy_outcome_overview() outlines the points of stable cells",
  {
    data_outcomes <-
      build_outcome_overview_fixture()

    res <-
      plot_human_proxy_outcome_overview(data_outcomes = data_outcomes)

    vec_n_layers <-
      base::length(res[["layers"]])

    data_stable <-
      ggplot2::layer_data(res, i = vec_n_layers)

    # Only the cells without flags get the bold outline.
    testthat::expect_equal(
      base::nrow(data_stable),
      base::sum(dplyr::pull(data_outcomes, "flag_text") == "")
    )

    testthat::expect_equal(
      base::unique(dplyr::pull(data_stable, "colour")),
      "black"
    )

    data_points <-
      ggplot2::layer_data(res, i = 3L)

    testthat::expect_true(
      base::all(
        dplyr::pull(data_stable, "stroke") >
          base::max(dplyr::pull(data_points, "stroke"))
      )
    )

    testthat::expect_false(
      res[["layers"]][[vec_n_layers]][["show.legend"]]
    )
  }
)
