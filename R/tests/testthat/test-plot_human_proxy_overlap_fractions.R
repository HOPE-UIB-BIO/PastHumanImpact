testthat::test_that(
  "plot_human_proxy_overlap_fractions() splits each bar into four parts",
  {
    data_summary <-
      build_overlap_summary_fixture()

    res <-
      plot_human_proxy_overlap_fractions(data_summary = data_summary)

    testthat::expect_s3_class(res, "ggplot")

    data_built <-
      ggplot2::ggplot_build(res)

    # 3 continental-group rows x 2 scale columns
    testthat::expect_equal(base::nrow(data_built[["layout"]][["layout"]]), 6L)

    data_plot <-
      res[["data"]]

    testthat::expect_true(
      base::all(dplyr::pull(data_plot, "record_set") == "all_estimable")
    )

    # 2 scales x 2 pairings x 3 regions x 4 parts
    testthat::expect_equal(base::nrow(data_plot), 48L)

    data_sums <-
      data_plot |>
      dplyr::summarise(
        total = base::sum(.data[["value"]]),
        .by = dplyr::all_of(c("analysis", "pairing", "region"))
      )

    testthat::expect_equal(
      dplyr::pull(data_sums, "total"),
      base::rep(0.45, 12L),
      tolerance = 1e-10
    )

    data_europe <-
      data_plot |>
      dplyr::filter(
        .data[["region"]] == "Europe",
        .data[["analysis"]] == "spatial_h1",
        .data[["pairing"]] == "spd_kk10"
      )

    testthat::expect_equal(
      dplyr::pull(data_europe, "value"),
      c(0.05, 0.05, 0.20, 0.15),
      tolerance = 1e-10
    )

    data_bars <-
      data_built[["data"]] |>
      purrr::keep(.p = ~ "fill" %in% base::names(.x)) |>
      purrr::pluck(1)

    testthat::expect_equal(
      base::length(base::unique(dplyr::pull(data_bars, "fill"))),
      4L
    )

    testthat::expect_true(
      palette_predictors[["human"]] %in% dplyr::pull(data_bars, "fill")
    )

    # Continental groups are horizontal rows, with the overall bar on top.
    list_scales <-
      ggplot2::layer_scales(res)

    testthat::expect_true(list_scales[["y"]][["is_discrete"]]())

    testthat::expect_false(list_scales[["x"]][["is_discrete"]]())

    # Pairings are on the y axis, the first one on top.
    testthat::expect_equal(
      utils::tail(list_scales[["y"]][["get_limits"]](), 1L),
      "SPD + KK10"
    )

    # Continental groups are panel rows, labelled on the left, the overall
    #    summary on top; scales are panel columns.
    data_layout <-
      data_built[["layout"]][["layout"]]

    testthat::expect_equal(
      base::as.character(
        dplyr::pull(
          dplyr::filter(data_layout, .data[["ROW"]] == 1L),
          "region_label"
        )
      ),
      base::rep("All continental groups", 2L)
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

    testthat::expect_equal(
      base::levels(dplyr::pull(data_plot, "analysis_label")),
      c("Spatial H1 (among sequences)", "Temporal H1 (through time)")
    )

    testthat::expect_equal(
      res[["scales"]][["get_scales"]]("fill")[["labels"]],
      c(
        "Human presence, not land use",
        "Shared by human presence and land use",
        "Land use, not human presence",
        "Other explained variation"
      )
    )
  }
)

testthat::test_that(
  "plot_human_proxy_overlap_fractions() draws negative parts below zero",
  {
    data_plot <-
      plot_human_proxy_overlap_fractions(
        data_summary = build_overlap_summary_fixture(),
        record_set = "main_shared"
      )[["data"]]

    testthat::expect_true(
      base::all(dplyr::pull(data_plot, "record_set") == "main_shared")
    )

    testthat::expect_equal(
      data_plot |>
        dplyr::filter(
          .data[["region"]] == "Asia",
          .data[["part"]] == "shared"
        ) |>
        dplyr::pull("value") |>
        base::unique(),
      -0.02
    )
  }
)

testthat::test_that(
  "plot_human_proxy_overlap_fractions() rejects incomplete input",
  {
    data_summary <-
      build_overlap_summary_fixture() |>
      dplyr::select(-dplyr::all_of("pairing"))

    testthat::expect_error(
      plot_human_proxy_overlap_fractions(data_summary = data_summary),
      "overlap-fraction plot"
    )

    testthat::expect_error(
      plot_human_proxy_overlap_fractions(
        data_summary = build_overlap_summary_fixture(),
        record_set = "missing_set"
      ),
      "overlap-fraction plot"
    )
  }
)

testthat::test_that(
  "plot_human_proxy_overlap_fractions() orders and names continental groups",
  {
    data_summary <-
      build_overlap_summary_fixture() |>
      dplyr::mutate(
        region = dplyr::if_else(
          .data[["region"]] == "Asia",
          "Latin America",
          .data[["region"]]
        )
      )

    data_plot <-
      plot_human_proxy_overlap_fractions(data_summary = data_summary)[["data"]]

    testthat::expect_equal(
      base::levels(dplyr::pull(data_plot, "region_label")),
      c("All continental groups", "Central & South America", "Europe")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_overlap_fractions() draws the shared part darkest",
  {
    res <-
      plot_human_proxy_overlap_fractions(
        data_summary = build_overlap_summary_fixture()
      )

    data_bars <-
      ggplot2::layer_data(res, i = 1L) |>
      dplyr::mutate(
        part = base::as.character(dplyr::pull(res[["data"]], "part"))
      ) |>
      dplyr::distinct(.data[["part"]], .data[["fill"]])

    vec_lightness <-
      data_bars |>
      dplyr::mutate(
        lightness = methods::as(
          colorspace::hex2RGB(.data[["fill"]]),
          "polarLUV"
        )@coords[, "L"]
      ) |>
      dplyr::select(dplyr::all_of(c("part", "lightness"))) |>
      tibble::deframe()

    # The overlap is the darkest human part, land use only the lightest.
    testthat::expect_lt(
      vec_lightness[["shared"]],
      vec_lightness[["demography_only"]]
    )

    testthat::expect_lt(
      vec_lightness[["demography_only"]],
      vec_lightness[["land_use_only"]]
    )
  }
)
