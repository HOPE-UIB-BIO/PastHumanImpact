testthat::test_that(
  "plot_human_proxy_group_forest() draws one facet row per labelled group",
  {
    list_fixture <-
      build_group_forest_fixture()

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]]
      )

    data_strips <-
      ggplot2::get_strip_labels(res) |>
      purrr::pluck("rows")

    testthat::expect_s3_class(res, "ggplot")

    testthat::expect_equal(
      base::as.character(dplyr::pull(data_strips, 1)),
      c(
        "North America", "Central & South America", "Europe", "Asia",
        "Oceania"
      )
    )

    testthat::expect_equal(base::nrow(res[["data"]]), 4L)

    testthat::expect_false(
      "All" %in% dplyr::pull(res[["data"]], "continental_group")
    )

    testthat::expect_false(
      "hyde_3_5_population" %in% dplyr::pull(res[["data"]], "human_proxy")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() puts the group labels on the left",
  {
    list_fixture <-
      build_group_forest_fixture()

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]]
      )

    list_theme <-
      ggplot2::theme_get() +
      res[["theme"]]

    testthat::expect_identical(
      purrr::pluck(res, "facet", "params", "switch"),
      "y"
    )

    testthat::expect_identical(
      purrr::pluck(list_theme, "strip.placement"),
      "outside"
    )

    # The proxy labels are on the right, so the left holds only the groups.
    testthat::expect_identical(
      res[["scales"]][["get_scales"]]("y")[["position"]],
      "right"
    )

    testthat::expect_equal(
      purrr::pluck(res[["theme"]], "strip.text.y.left", "angle"),
      0
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() gives each proxy its point shape",
  {
    list_fixture <-
      build_group_forest_fixture()

    vec_proxy_labels <-
      c(
        spd = "SPD",
        kk10 = "KK10",
        hyde_3_5_population = "HYDE 3.5 population"
      )

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        proxy_labels = vec_proxy_labels,
        group_labels = list_fixture[["group_labels"]]
      )

    int_points <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomPoint")
      )

    data_points <-
      ggplot2::layer_data(res, i = int_points)

    # Square for SPD, diamond for KK10, and the downward triangle for HYDE
    #    3.5 population; no proxy is drawn as a circle.
    testthat::expect_setequal(
      base::unique(dplyr::pull(data_points, "shape")),
      c(22, 23, 25)
    )

    testthat::expect_false(
      base::any(dplyr::pull(data_points, "shape") %in% c(1, 16, 19, 20, 21))
    )

    # Filled points take the colour of their class as fill.
    data_filled <-
      data_points |>
      dplyr::filter(.data[["fill"]] != "white")

    testthat::expect_equal(
      base::toupper(dplyr::pull(data_filled, "fill")),
      base::toupper(dplyr::pull(data_filled, "colour"))
    )

    res_custom <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        proxy_labels = c(spd = "SPD"),
        proxy_shapes = c(spd = 24),
        group_labels = list_fixture[["group_labels"]]
      )

    testthat::expect_equal(
      base::unique(
        dplyr::pull(ggplot2::layer_data(res_custom, i = int_points), "shape")
      ),
      24
    )

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        proxy_labels = c(spd = "SPD", kk10 = "KK10"),
        proxy_shapes = c(spd = 22)
      ),
      regexp = "proxy_shapes"
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() names the colour legend by its points",
  {
    list_fixture <-
      build_group_forest_fixture()

    res_groups <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]]
      )

    res_overall <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = c(All = "Overall")
      )

    res_mixed <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = list_fixture[["group_labels"]]
      )

    vec_side_labels <-
      c("Human", "Mixed", "Climate")

    testthat::expect_equal(
      dplyr::pull(ggplot2::get_guide_data(res_groups, "colour"), ".label"),
      vec_side_labels
    )

    testthat::expect_equal(
      purrr::chuck(ggplot2::get_labs(res_groups), "colour"),
      "95 % interval"
    )

    testthat::expect_equal(
      dplyr::pull(ggplot2::get_guide_data(res_overall, "colour"), ".label"),
      c("Human", "Mixed", "Climate")
    )

    testthat::expect_equal(
      purrr::chuck(ggplot2::get_labs(res_overall), "colour"),
      "Outcome class"
    )

    testthat::expect_equal(
      dplyr::pull(ggplot2::get_guide_data(res_mixed, "colour"), ".label"),
      vec_side_labels
    )

    testthat::expect_null(ggplot2::get_guide_data(res_mixed, "shape"))
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() hides the colour legend without intervals",
  {
    list_fixture <-
      build_group_forest_fixture()

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = c(Oceania = "Oceania")
      )

    testthat::expect_null(ggplot2::get_guide_data(res, "colour"))
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() colours points by the side of zero",
  {
    list_fixture <-
      build_group_forest_fixture()

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        proxy_labels = c(
          spd = "SPD",
          kk10 = "KK10",
          hyde_3_5_population = "HYDE 3.5 population"
        ),
        group_labels = list_fixture[["group_labels"]]
      )

    int_points <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomPoint")
      )

    data_points <-
      ggplot2::layer_data(res, i = int_points) |>
      dplyr::arrange(.data[["PANEL"]], .data[["y"]])

    testthat::expect_equal(base::nrow(data_points), 9L)

    # The colour legend shows interval lines, so its keys never look like
    #    the shape of a proxy.
    int_intervals <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomLinerange")
      )

    testthat::expect_true(res[["layers"]][[int_intervals]][["show.legend"]])

    testthat::expect_false(res[["layers"]][[int_points]][["show.legend"]])

    testthat::expect_equal(
      dplyr::pull(data_points, "colour"),
      c(
        base::rep(
          c(
            palette_predictors[["human"]], common_gray,
            palette_predictors[["climate"]]
          ),
          times = 2L
        ),
        "black", "black", "black"
      ) |>
        base::unname()
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() marks rows without an interval",
  {
    list_fixture <-
      build_group_forest_fixture()

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = list_fixture[["group_labels"]]
      )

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

    int_labels <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomText")
      )

    data_points <-
      ggplot2::layer_data(res, i = int_points)

    data_hollow <-
      data_points |>
      dplyr::filter(.data[["PANEL"]] == 3L)

    data_labels <-
      ggplot2::layer_data(res, i = int_labels)

    # Rows without an interval keep the shape of their proxy, hollow.
    testthat::expect_equal(
      dplyr::pull(data_hollow, "shape"),
      base::unname(shapes_human_proxies[c("spd", "kk10")])
    )

    testthat::expect_equal(
      dplyr::pull(data_hollow, "fill"),
      c("white", "white")
    )

    testthat::expect_equal(
      base::sum(dplyr::pull(data_points, "fill") != "white"),
      4L
    )

    testthat::expect_equal(
      base::nrow(ggplot2::layer_data(res, i = int_intervals)),
      4L
    )

    testthat::expect_equal(
      dplyr::pull(data_labels, "label"),
      c("n = 3, too few", "n = 3, too few")
    )

    testthat::expect_equal(dplyr::pull(data_labels, "hjust"), c(-0.2, 1.2))
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() labels intervals that were not estimated",
  {
    list_fixture <-
      build_group_forest_fixture()

    data_group_metrics <-
      list_fixture[["data_group_metrics"]] |>
      dplyr::mutate(
        interval_status = dplyr::if_else(
          .data[["human_proxy"]] == "kk10" &
            .data[["continental_group"]] == "Europe",
          "not_estimated",
          .data[["interval_status"]]
        ),
        estimate = dplyr::if_else(
          .data[["human_proxy"]] == "spd" &
            .data[["continental_group"]] == "Oceania",
          NA_real_,
          .data[["estimate"]]
        )
      )

    res <-
      plot_human_proxy_group_forest(data_group_metrics = data_group_metrics)

    int_labels <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomText")
      )

    testthat::expect_no_warning(ggplot2::ggplot_build(res))

    testthat::expect_setequal(
      dplyr::pull(ggplot2::layer_data(res, i = int_labels), "label"),
      c("n = 3, too few", "not estimated")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() draws ridges for large groups only",
  {
    list_fixture <-
      build_group_forest_fixture()

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        data_record_balances = list_fixture[["data_record_balances"]],
        group_labels = list_fixture[["group_labels"]]
      )

    res_all <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        data_record_balances = list_fixture[["data_record_balances"]],
        group_labels = list_fixture[["group_labels"]],
        min_ridge_records = 2L
      )

    int_ridges <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomDensityRidges")
      )

    data_ridges <-
      ggplot2::layer_data(res, i = int_ridges) |>
      dplyr::distinct(.data[["PANEL"]], .data[["group"]])

    data_ridges_all <-
      ggplot2::layer_data(res_all, i = int_ridges) |>
      dplyr::distinct(.data[["PANEL"]], .data[["group"]])

    testthat::expect_gt(int_ridges, 0L)

    testthat::expect_equal(base::nrow(data_ridges), 4L)

    testthat::expect_setequal(
      base::as.integer(dplyr::pull(data_ridges, "PANEL")),
      c(1L, 2L)
    )

    testthat::expect_equal(base::nrow(data_ridges_all), 6L)
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() pools all records in the overall ridge",
  {
    list_fixture <-
      build_group_forest_fixture()

    data_record_balances <-
      list_fixture[["data_record_balances"]] |>
      dplyr::mutate(
        balance = dplyr::if_else(
          .data[["continental_group"]] == "Oceania",
          1,
          .data[["balance"]]
        )
      )

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        data_record_balances = data_record_balances,
        group_labels = list_fixture[["group_labels"]]
      )

    int_ridges <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomDensityRidges")
      )

    data_ridges <-
      ggplot2::layer_data(res, i = int_ridges) |>
      dplyr::filter(.data[["x"]] > 0.9)

    testthat::expect_gt(
      base::max(
        dplyr::filter(data_ridges, .data[["PANEL"]] == 1L) |>
          dplyr::pull("density")
      ),
      0.1
    )

    testthat::expect_lt(
      base::max(
        dplyr::filter(data_ridges, .data[["PANEL"]] == 2L) |>
          dplyr::pull("density")
      ),
      1e-6
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() draws no ridges without record balances",
  {
    list_fixture <-
      build_group_forest_fixture()

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]]
      )

    testthat::expect_s3_class(res, "ggplot")

    testthat::expect_false(
      base::any(
        purrr::map_lgl(
          res[["layers"]],
          ~ base::inherits(.x[["geom"]], "GeomDensityRidges")
        )
      )
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() spaces rows alike with or without ridges",
  {
    list_fixture <-
      build_group_forest_fixture()

    res_ridged <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        data_record_balances = list_fixture[["data_record_balances"]],
        group_labels = list_fixture[["group_labels"]]
      ) |>
      ggplot2::ggplot_build()

    res_plain <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = list_fixture[["group_labels"]]
      ) |>
      ggplot2::ggplot_build()

    testthat::expect_equal(
      res_ridged[["layout"]][["panel_params"]][[1]][["y.range"]],
      res_plain[["layout"]][["panel_params"]][[1]][["y.range"]]
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() keeps only the labelled groups",
  {
    list_fixture <-
      build_group_forest_fixture()

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = c(Europe = "Europe", All = "Overall")
      )

    data_strips <-
      ggplot2::get_strip_labels(res) |>
      purrr::pluck("rows")

    testthat::expect_equal(
      base::as.character(dplyr::pull(data_strips, 1)),
      c("Europe", "Overall")
    )

    testthat::expect_equal(base::nrow(res[["data"]]), 4L)
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() validates its inputs",
  {
    list_fixture <-
      build_group_forest_fixture()

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = tibble::tibble(human_proxy = "spd")
      ),
      regexp = "Group forest plot inputs"
    )

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        proxy_labels = c(events = "Events")
      ),
      regexp = "Group forest plot inputs"
    )

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        min_ridge_records = 1L
      ),
      regexp = "Group forest plot inputs"
    )

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        x_label = c("a", "b")
      ),
      regexp = "Group forest plot inputs"
    )

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        label_intervals = NA
      ),
      regexp = "Group forest plot inputs"
    )

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = c("North America", "Europe")
      ),
      regexp = "Group forest plot inputs"
    )

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = dplyr::bind_rows(
          list_fixture[["data_group_metrics"]],
          list_fixture[["data_group_metrics"]]
        )
      ),
      regexp = "one row per proxy and group"
    )

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        data_record_balances = tibble::tibble(human_proxy = "spd")
      ),
      regexp = "Record balances need"
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() places labels away from zero",
  {
    list_fixture <-
      build_group_forest_fixture()

    data_group_metrics <-
      list_fixture[["data_group_metrics"]] |>
      dplyr::mutate(
        lwr_95 = dplyr::if_else(
          .data[["human_proxy"]] == "spd" &
            .data[["continental_group"]] == "All",
          -1,
          .data[["lwr_95"]]
        ),
        upr_95 = dplyr::if_else(
          .data[["human_proxy"]] == "spd" &
            .data[["continental_group"]] == "All",
          1,
          .data[["upr_95"]]
        )
      )

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = data_group_metrics,
        group_labels = list_fixture[["group_labels"]]
      )

    int_labels <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomText")
      )

    data_labels <-
      ggplot2::layer_data(res, i = int_labels)

    testthat::expect_equal(dplyr::pull(data_labels, "x"), c(-0.4, 0.2))

    testthat::expect_equal(dplyr::pull(data_labels, "hjust"), c(1.2, -0.2))
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() keeps ridgelines within the limits",
  {
    list_fixture <-
      build_group_forest_fixture()

    data_record_balances <-
      list_fixture[["data_record_balances"]] |>
      dplyr::mutate(
        balance = dplyr::if_else(
          base::seq_along(.data[["balance"]]) <= 10L,
          1,
          .data[["balance"]]
        )
      )

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        data_record_balances = data_record_balances,
        group_labels = list_fixture[["group_labels"]]
      )

    int_ridges <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomDensityRidges")
      )

    data_ridges <-
      ggplot2::layer_data(res, i = int_ridges)

    data_europe_spd <-
      data_ridges |>
      dplyr::filter(
        .data[["PANEL"]] == 2L,
        .data[["y"]] == 2L
      )

    testthat::expect_equal(
      base::range(dplyr::pull(data_ridges, "x")),
      c(-1, 1)
    )
    # Reflection keeps the mass of the records at the bound inside the
    #    limits, so the density at the bound is the largest of the ridge.
    value_x_peak <-
      data_europe_spd |>
      dplyr::slice_max(
        order_by = .data[["density"]],
        n = 1L,
        with_ties = FALSE
      ) |>
      dplyr::pull("x")

    testthat::expect_equal(value_x_peak, 1)

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        data_record_balances = dplyr::mutate(
          list_fixture[["data_record_balances"]],
          balance = .data[["balance"]] + 2
        ),
        group_labels = list_fixture[["group_labels"]]
      ),
      regexp = "balance_limits"
    )

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        balance_limits = c(1, -1)
      ),
      regexp = "Group forest plot inputs"
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() prints intervals on request",
  {
    list_fixture <-
      build_group_forest_fixture()

    res_plain <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = c(All = "Overall")
      )

    res_labelled <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = c(All = "Overall"),
        label_intervals = TRUE
      )

    vec_label_layers <-
      purrr::map_lgl(
        res_labelled[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomLabel")
      ) |>
      base::which()

    data_interval_labels <-
      ggplot2::layer_data(res_labelled, i = vec_label_layers)

    testthat::expect_false(
      base::any(
        purrr::map_lgl(
          res_plain[["layers"]],
          ~ base::inherits(.x[["geom"]], "GeomLabel")
        )
      )
    )

    testthat::expect_length(vec_label_layers, 1L)

    testthat::expect_setequal(
      dplyr::pull(data_interval_labels, "label"),
      c("-0.30 (-0.35, -0.25)", "0.05 (-0.02, 0.12)")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() keeps the sign of bounds near zero",
  {
    list_fixture <-
      build_group_forest_fixture()

    data_group_metrics <-
      list_fixture[["data_group_metrics"]] |>
      dplyr::mutate(
        upr_95 = dplyr::if_else(
          .data[["human_proxy"]] == "spd" &
            .data[["continental_group"]] == "All",
          -0.000277,
          .data[["upr_95"]]
        )
      )

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = data_group_metrics,
        group_labels = c(All = "Overall"),
        label_intervals = TRUE
      )

    vec_label_layers <-
      purrr::map_lgl(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomLabel")
      ) |>
      base::which()

    data_interval_labels <-
      ggplot2::layer_data(res, i = vec_label_layers)

    # A bound that would round to zero gets one more decimal place.
    testthat::expect_true(
      "-0.30 (-0.35, -0.0003)" %in%
        dplyr::pull(data_interval_labels, "label")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() prints intervals on a white background",
  {
    list_fixture <-
      build_group_forest_fixture()

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = c(All = "Overall"),
        label_intervals = TRUE
      )

    int_interval_labels <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomLabel")
      )

    # The background hides the zero line and the ridgelines behind the
    #    numbers; the label has no border.
    testthat::expect_equal(
      base::unique(
        dplyr::pull(
          ggplot2::layer_data(res, i = int_interval_labels),
          "fill"
        )
      ),
      "white"
    )

    testthat::expect_true(
      base::is.na(
        res[["layers"]][[int_interval_labels]][["geom_params"]][[
          "border.colour"
        ]]
      )
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() runs interval labels inwards",
  {
    list_fixture <-
      build_group_forest_fixture()

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = c(All = "Overall"),
        label_intervals = TRUE
      )

    int_interval_labels <-
      purrr::detect_index(
        res[["layers"]],
        ~ base::inherits(.x[["geom"]], "GeomLabel")
      )

    data_label_positions <-
      ggplot2::layer_data(res, i = int_interval_labels) |>
      dplyr::arrange(.data[["x"]])

    # The panel spans -0.35 to 0.12: the SPD label starts at the lower end of
    #    its interval, the KK10 label ends at the upper end of its interval.
    testthat::expect_equal(
      dplyr::pull(data_label_positions, "x"),
      c(-0.35, 0.12)
    )

    testthat::expect_equal(
      dplyr::pull(data_label_positions, "hjust"),
      c(0, 1)
    )
  }
)

testthat::test_that(
  "plot_human_proxy_group_forest() prints flags and outlines stable rows",
  {
    list_fixture <-
      build_group_forest_fixture()

    data_flags <-
      tibble::tibble(
        human_proxy = c("spd", "kk10", "hyde_3_5_population"),
        continental_group = "All",
        flag_text = c("", "P, R", "")
      )

    vec_proxy_labels <-
      c(spd = "SPD", kk10 = "KK10", hyde_3_5_population = "HYDE population")

    res_plain <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = list_fixture[["group_labels"]],
        proxy_labels = vec_proxy_labels
      )

    res <-
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = list_fixture[["group_labels"]],
        proxy_labels = vec_proxy_labels,
        data_flags = data_flags
      )

    int_n_extra <-
      base::length(res[["layers"]]) - base::length(res_plain[["layers"]])

    testthat::expect_equal(int_n_extra, 2L)

    vec_n_layers <-
      base::length(res[["layers"]])

    data_flag_text <-
      ggplot2::layer_data(res, i = vec_n_layers - 1L)

    # Only the flagged overall row gets a label, right of its interval.
    testthat::expect_equal(dplyr::pull(data_flag_text, "label"), "P, R")

    testthat::expect_gt(dplyr::pull(data_flag_text, "x"), 0.12)

    data_stable <-
      ggplot2::layer_data(res, i = vec_n_layers)

    # The two unflagged overall rows are outlined in black.
    testthat::expect_equal(base::nrow(data_stable), 2L)

    testthat::expect_equal(
      base::unique(dplyr::pull(data_stable, "colour")),
      "black"
    )

    testthat::expect_error(
      plot_human_proxy_group_forest(
        data_group_metrics = list_fixture[["data_group_metrics"]],
        group_labels = list_fixture[["group_labels"]],
        data_flags = dplyr::select(data_flags, -"flag_text")
      ),
      regexp = "data_flags"
    )
  }
)
