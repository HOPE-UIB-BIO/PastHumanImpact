testthat::test_that(
  "plot_h1_temporal_composition_by_proxy() lays out proxy bands per group",
  {
    data_stack <-
      build_proxy_composition_fixture()

    res <-
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(kk10 = "KK10", spd = "SPD", events = "Events"),
        supplementary_proxies = "events"
      )

    testthat::expect_s3_class(res, "ggplot")

    data_plot <-
      res[["data"]]

    # 6 SPD, 9 estimable KK10, and 12 event units, three predictors each.
    testthat::expect_equal(base::nrow(data_plot), 81L)

    testthat::expect_equal(
      base::levels(dplyr::pull(data_plot, "proxy_label")),
      c("KK10", "SPD", "Events\n(supplementary)")
    )

    testthat::expect_equal(
      base::levels(base::droplevels(dplyr::pull(data_plot, "region"))),
      c("Europe", "Asia")
    )

    testthat::expect_setequal(
      base::as.character(dplyr::pull(data_plot, "predictor")),
      c("human", "climate", "space")
    )

    data_layout <-
      ggplot2::ggplot_build(res)[["layout"]][["layout"]]

    # One panel row per continental group and a single column.
    testthat::expect_equal(base::nrow(data_layout), 2L)

    testthat::expect_equal(base::max(dplyr::pull(data_layout, "COL")), 1L)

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

    # The proxies are bands within each group, the first one on top.
    list_y_scale <-
      ggplot2::layer_scales(res)[["y"]]

    testthat::expect_equal(
      list_y_scale[["get_labels"]](),
      c("Events\n(supplementary)", "SPD", "KK10")
    )

    data_layer <-
      ggplot2::layer_data(res, i = 1L)

    data_bands <-
      res[["data"]] |>
      dplyr::summarise(
        y_low = base::min(.data[["ymin"]]),
        y_high = base::max(.data[["ymax"]]),
        .by = dplyr::all_of("proxy_label")
      ) |>
      dplyr::arrange(.data[["y_low"]])

    testthat::expect_equal(
      base::as.character(dplyr::pull(data_bands, "proxy_label")),
      c("Events\n(supplementary)", "SPD", "KK10")
    )

    # Bands do not overlap.
    testthat::expect_true(
      base::all(
        utils::head(dplyr::pull(data_bands, "y_high"), -1L) <
          utils::tail(dplyr::pull(data_bands, "y_low"), -1L)
      )
    )

    testthat::expect_equal(base::nrow(data_layer), 81L)
  }
)

testthat::test_that(
  "plot_h1_temporal_composition_by_proxy() colours human by proxy type",
  {
    data_stack <-
      build_proxy_composition_fixture()

    res <-
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(spd = "SPD", events = "Events"),
        event_human_colour = "#DC702E"
      )

    data_plot <-
      res[["data"]]

    data_fill <-
      data_plot |>
      dplyr::distinct(
        .data[["human_proxy"]],
        .data[["predictor"]],
        .data[["fill_group"]]
      ) |>
      dplyr::mutate(
        dplyr::across(
          .cols = dplyr::everything(),
          .fns = base::as.character
        )
      ) |>
      dplyr::arrange(.data[["human_proxy"]], .data[["predictor"]])

    testthat::expect_equal(
      dplyr::pull(data_fill, "fill_group"),
      c("climate", "human_events", "space", "climate", "human", "space")
    )

    vec_fill <-
      ggplot2::layer_data(res, i = 1L) |>
      dplyr::pull("fill") |>
      base::unique() |>
      base::toupper()

    testthat::expect_true(
      base::toupper(palette_predictors[["human"]]) %in% vec_fill
    )

    testthat::expect_true("#DC702E" %in% vec_fill)

    testthat::expect_true(
      base::toupper(palette_predictors[["climate"]]) %in% vec_fill
    )
  }
)

testthat::test_that(
  "plot_h1_temporal_composition_by_proxy() drops rows outside the stack",
  {
    data_stack <-
      build_proxy_composition_fixture()

    res <-
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(hyde_3_5_population = "HYDE 3.5 population")
      )

    data_plot <-
      res[["data"]]

    testthat::expect_equal(base::nrow(data_plot), 9L)

    testthat::expect_equal(
      base::unique(base::as.character(dplyr::pull(data_plot, "region"))),
      "Oceania"
    )

    data_sums <-
      data_plot |>
      dplyr::summarise(
        total = base::sum(.data[["allocation"]]),
        .by = dplyr::all_of("age")
      )

    testthat::expect_equal(
      dplyr::pull(data_sums, "total"),
      base::rep(1, 3L),
      tolerance = 1e-10
    )
  }
)

testthat::test_that(
  "plot_h1_temporal_composition_by_proxy() stacks human at the bottom",
  {
    data_stack <-
      build_proxy_composition_fixture()

    res <-
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(spd = "SPD")
      )

    data_layer <-
      ggplot2::layer_data(res, i = 1L) |>
      dplyr::mutate(
        fill = base::toupper(.data[["fill"]])
      )

    # Human shares (0.5) sit on the axis, and space (0.2) closes each stack.
    data_human <-
      data_layer |>
      dplyr::filter(
        .data[["fill"]] == base::toupper(palette_predictors[["human"]])
      )

    data_space <-
      data_layer |>
      dplyr::filter(.data[["fill"]] == "#A79BB8")

    testthat::expect_equal(base::nrow(data_human), 6L)

    testthat::expect_equal(
      dplyr::pull(data_human, "ymin"),
      base::rep(0, 6L),
      tolerance = 1e-10
    )

    testthat::expect_equal(
      dplyr::pull(data_human, "ymax"),
      base::rep(0.5, 6L),
      tolerance = 1e-10
    )

    testthat::expect_equal(
      dplyr::pull(data_space, "ymax"),
      base::rep(1, 6L),
      tolerance = 1e-10
    )
  }
)

testthat::test_that(
  "plot_h1_temporal_composition_by_proxy() aborts on stacks not one",
  {
    data_stack <-
      build_proxy_composition_fixture() |>
      dplyr::mutate(
        allocation = dplyr::if_else(
          .data[["human_proxy"]] == "spd" &
            .data[["region"]] == "Europe" &
            .data[["age"]] == 2500 &
            .data[["predictor"]] == "space",
          0.3,
          .data[["allocation"]]
        )
      )

    testthat::expect_error(
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(spd = "SPD")
      ),
      regexp = "sum to one"
    )
  }
)

testthat::test_that(
  "plot_h1_temporal_composition_by_proxy() validates its arguments",
  {
    data_stack <-
      build_proxy_composition_fixture()

    testthat::expect_error(
      plot_h1_temporal_composition_by_proxy(
        data_stack = dplyr::select(data_stack, -"allocation"),
        proxy_labels = c(spd = "SPD")
      ),
      regexp = "columns"
    )

    testthat::expect_error(
      plot_h1_temporal_composition_by_proxy(
        data_stack = base::as.list(data_stack),
        proxy_labels = c(spd = "SPD")
      ),
      regexp = "data frame"
    )

    testthat::expect_error(
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(spd = "SPD"),
        continental_group_labels = c(Europe = "Europe")
      ),
      regexp = "Asia"
    )

    testthat::expect_error(
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = "SPD"
      ),
      regexp = "proxy_labels"
    )

    testthat::expect_error(
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(spd = "SPD", hyde_3_5_land_use = "HYDE")
      ),
      regexp = "hyde_3_5_land_use"
    )

    testthat::expect_error(
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(spd = "SPD"),
        supplementary_proxies = "events"
      ),
      regexp = "supplementary_proxies"
    )

    testthat::expect_error(
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(spd = "SPD"),
        continental_group_labels = c("Europe", "Asia")
      ),
      regexp = "continental_group_labels"
    )

    testthat::expect_error(
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(spd = "SPD"),
        space_colour = c("#A79BB8", "#6F5B8B")
      ),
      regexp = "colour"
    )
  }
)

testthat::test_that(
  "plot_h1_temporal_composition_by_proxy() fades supplementary bands",
  {
    data_stack <-
      build_proxy_composition_fixture()

    res <-
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(kk10 = "KK10", spd = "SPD", events = "Events"),
        supplementary_proxies = "events",
        supplementary_alpha = 0.5
      )

    data_alpha <-
      res[["data"]] |>
      dplyr::mutate(
        alpha = dplyr::pull(ggplot2::layer_data(res, i = 1L), "alpha")
      ) |>
      dplyr::distinct(.data[["human_proxy"]], .data[["alpha"]]) |>
      dplyr::arrange(.data[["human_proxy"]])

    testthat::expect_equal(
      dplyr::pull(data_alpha, "alpha"),
      c(0.5, 1, 1)
    )

    testthat::expect_error(
      plot_h1_temporal_composition_by_proxy(
        data_stack = data_stack,
        proxy_labels = c(kk10 = "KK10"),
        supplementary_alpha = 2
      ),
      regexp = "supplementary_alpha"
    )
  }
)
