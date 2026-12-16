data_agreement_summary_fixture <-
  tibble::tibble(
    continental_group = base::rep(
      c("All continental groups", "Europe", "Asia", "Oceania"),
      each = 4L
    ),
    n_human_dominant = base::rep(0:3, times = 4L),
    n_proxies = 3L,
    n_records = c(
      10L, 20L, 30L, 40L,
      4L, 3L, 2L, 1L,
      6L, 0L, 3L, 3L,
      0L, 1L, 1L, 1L
    )
  )

testthat::test_that(
  "plot_human_proxy_agreement_bars() draws one bar per labelled group",
  {
    res <-
      plot_human_proxy_agreement_bars(
        data_agreement_summary = data_agreement_summary_fixture
      )

    testthat::expect_s3_class(res, "ggplot")

    data_plot <-
      res[["data"]]

    testthat::expect_false(
      "All continental groups" %in%
        dplyr::pull(data_plot, "continental_group")
    )

    # The first labelled group is drawn on top, so it is the last level.
    testthat::expect_equal(
      base::levels(dplyr::pull(data_plot, "group_label")),
      c("Oceania", "Asia", "Europe")
    )

    testthat::expect_equal(
      base::levels(dplyr::pull(data_plot, "agreement_class")),
      c("0 of 3", "1 of 3", "2 of 3", "3 of 3")
    )

    data_shares <-
      data_plot |>
      dplyr::summarise(
        share_total = base::sum(.data[["share_records"]]),
        .by = "continental_group"
      )

    testthat::expect_equal(
      dplyr::pull(data_shares, "share_total"),
      base::rep(1, 3L)
    )

    testthat::expect_equal(
      data_plot |>
        dplyr::filter(
          .data[["continental_group"]] == "Europe",
          .data[["n_human_dominant"]] == 0L
        ) |>
        dplyr::pull("share_records"),
      0.4
    )
  }
)

testthat::test_that(
  "plot_human_proxy_agreement_bars() uses the agreement colours",
  {
    res <-
      plot_human_proxy_agreement_bars(
        data_agreement_summary = data_agreement_summary_fixture
      )

    data_bars <-
      ggplot2::layer_data(res, i = 1L)

    vec_fill <-
      base::toupper(base::unique(dplyr::pull(data_bars, "fill")))

    testthat::expect_true(
      base::all(
        vec_fill %in%
          base::toupper(build_human_proxy_agreement_colours(n_proxies = 3L))
      )
    )

    testthat::expect_equal(
      dplyr::pull(ggplot2::get_guide_data(res, "fill"), ".label"),
      c("0 of 3", "1 of 3", "2 of 3", "3 of 3")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_agreement_bars() keeps the given group order",
  {
    res <-
      plot_human_proxy_agreement_bars(
        data_agreement_summary = data_agreement_summary_fixture,
        group_labels = c(Asia = "Asia", Europe = "Europe")
      )

    testthat::expect_equal(
      base::levels(dplyr::pull(res[["data"]], "group_label")),
      c("Europe", "Asia")
    )

    testthat::expect_false(
      "Oceania" %in% dplyr::pull(res[["data"]], "continental_group")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_agreement_bars() validates input",
  {
    testthat::expect_error(
      plot_human_proxy_agreement_bars(
        data_agreement_summary = dplyr::select(
          data_agreement_summary_fixture,
          -"n_records"
        )
      ),
      "not valid"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_bars(
        data_agreement_summary = dplyr::mutate(
          data_agreement_summary_fixture,
          n_records = -1L
        )
      ),
      "not valid"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_bars(
        data_agreement_summary = data_agreement_summary_fixture,
        group_labels = c(Mars = "Mars")
      ),
      "not valid"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_bars(
        data_agreement_summary = data_agreement_summary_fixture,
        group_labels = 1
      ),
      "not valid"
    )
  }
)

testthat::test_that(
  "plot_human_proxy_agreement_bars() keeps a group without records",
  {
    data_empty_group <-
      dplyr::bind_rows(
        data_agreement_summary_fixture,
        tibble::tibble(
          continental_group = "North America",
          n_human_dominant = 0:3,
          n_proxies = 3L,
          n_records = 0L
        )
      )

    data_plot <-
      plot_human_proxy_agreement_bars(
        data_agreement_summary = data_empty_group
      )[["data"]]

    testthat::expect_true(
      "North America" %in% base::levels(dplyr::pull(data_plot, "group_label"))
    )

    testthat::expect_equal(
      data_plot |>
        dplyr::filter(.data[["continental_group"]] == "North America") |>
        dplyr::pull("share_records"),
      base::rep(0, 4L)
    )
  }
)

testthat::test_that(
  "plot_human_proxy_agreement_bars() labels segments above the minimum",
  {
    res_default <-
      plot_human_proxy_agreement_bars(
        data_agreement_summary = data_agreement_summary_fixture
      )

    res_wide <-
      plot_human_proxy_agreement_bars(
        data_agreement_summary = data_agreement_summary_fixture,
        min_label_share = 0.35
      )

    # Default 0.06: Europe 4, Asia 3, and Oceania 3 segments are labelled;
    #   at 0.35 only the Europe 0.4 and the Asia 0.5 segments remain.
    testthat::expect_equal(
      base::nrow(ggplot2::layer_data(res_default, i = 2L)),
      10L
    )

    testthat::expect_equal(
      base::nrow(ggplot2::layer_data(res_wide, i = 2L)),
      2L
    )

    testthat::expect_error(
      plot_human_proxy_agreement_bars(
        data_agreement_summary = data_agreement_summary_fixture,
        min_label_share = 1.5
      ),
      "not valid"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_bars(
        data_agreement_summary = data_agreement_summary_fixture,
        min_label_share = "0.1"
      ),
      "not valid"
    )
  }
)
