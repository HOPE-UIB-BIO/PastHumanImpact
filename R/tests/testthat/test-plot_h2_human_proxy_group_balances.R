data_h2_group_balances_fixture <-
  tibble::tibble(
    human_proxy = c("spd", "spd", "kk10", "kk10", "spd", "events"),
    age_window = c(
      "common_cohort", "common_cohort", "common_cohort", "native",
      "native", "native"
    ),
    continental_group = c(
      "Europe", "Asia", "Europe", "Latin America", "Europe", "Europe"
    ),
    balance = c(-0.5, 0.2, 0.1, -1, 0.4, 0.3),
    weight = c(0.3, 0.1, 0.2, 0.05, 0.4, 0.2)
  )

testthat::test_that(
  "plot_h2_human_proxy_group_balances() draws the labelled groups",
  {
    res <-
      plot_h2_human_proxy_group_balances(
        data_group_balances = data_h2_group_balances_fixture
      )

    testthat::expect_s3_class(res, "ggplot")

    data_plot <-
      res[["data"]]

    testthat::expect_equal(base::nrow(data_plot), 5L)

    testthat::expect_false(
      "events" %in% dplyr::pull(data_plot, "human_proxy")
    )

    data_strips <-
      ggplot2::get_strip_labels(res)

    testthat::expect_equal(
      base::as.character(dplyr::pull(purrr::chuck(data_strips, "rows"), 1)),
      c(
        "North America", "Central & South America", "Europe", "Asia",
        "Oceania"
      )
    )

    testthat::expect_equal(
      base::as.character(dplyr::pull(purrr::chuck(data_strips, "cols"), 1)),
      c("Native window", "Common cohort")
    )

    # The first labelled proxy is drawn on top, so it is the last level.
    testthat::expect_equal(
      base::levels(dplyr::pull(data_plot, "proxy_label")),
      c("Land use (HYDE)", "Land use (KK10)", "Human presence (SPD)")
    )
  }
)

testthat::test_that(
  "plot_h2_human_proxy_group_balances() puts the group labels on the left",
  {
    res <-
      plot_h2_human_proxy_group_balances(
        data_group_balances = data_h2_group_balances_fixture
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
  "plot_h2_human_proxy_group_balances() maps the balance to fill",
  {
    res <-
      plot_h2_human_proxy_group_balances(
        data_group_balances = data_h2_group_balances_fixture
      )

    data_points <-
      ggplot2::layer_data(res, i = 2L)

    testthat::expect_equal(base::nrow(data_points), 5L)

    vec_fill <-
      base::toupper(dplyr::pull(data_points, "fill"))

    # The most negative balance takes the climate end of the scale.
    testthat::expect_equal(
      vec_fill[dplyr::pull(data_points, "x") == -1],
      base::toupper(palette_predictors[["climate"]])
    )

    # Jitter moves points only vertically.
    testthat::expect_setequal(
      dplyr::pull(data_points, "x"),
      c(-0.5, 0.2, 0.1, -1, 0.4)
    )
  }
)

testthat::test_that(
  "plot_h2_human_proxy_group_balances() validates input",
  {
    testthat::expect_error(
      plot_h2_human_proxy_group_balances(
        data_group_balances = dplyr::select(
          data_h2_group_balances_fixture,
          -"weight"
        )
      ),
      "not valid"
    )

    testthat::expect_error(
      plot_h2_human_proxy_group_balances(
        data_group_balances = dplyr::mutate(
          data_h2_group_balances_fixture,
          balance = 2
        )
      ),
      "not valid"
    )

    testthat::expect_error(
      plot_h2_human_proxy_group_balances(
        data_group_balances = dplyr::mutate(
          data_h2_group_balances_fixture,
          weight = -1
        )
      ),
      "not valid"
    )

    testthat::expect_error(
      plot_h2_human_proxy_group_balances(
        data_group_balances = data_h2_group_balances_fixture,
        proxy_labels = 1
      ),
      "not valid"
    )

    testthat::expect_error(
      plot_h2_human_proxy_group_balances(
        data_group_balances = data_h2_group_balances_fixture,
        window_labels = c("Common cohort", "Native window")
      ),
      "not valid"
    )

    testthat::expect_error(
      plot_h2_human_proxy_group_balances(
        data_group_balances = data_h2_group_balances_fixture,
        group_labels = base::list(Europe = "Europe")
      ),
      "not valid"
    )

    testthat::expect_error(
      plot_h2_human_proxy_group_balances(
        data_group_balances = data_h2_group_balances_fixture,
        x_label = 1
      ),
      "not valid"
    )
  }
)
