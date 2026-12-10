testthat::test_that(
  "plot_human_proxy_agreement_map() colours records by agreement",
  {
    data_agreement <-
      tibble::tibble(
        dataset_id = c("rec_d", "rec_a", "rec_c", "rec_b"),
        long = c(10, -100, 80, 20),
        lat = c(50, 45, 40, -30),
        n_proxies = 3L,
        n_human_dominant = c(3L, 0L, 1L, 3L)
      )

    data_world <-
      tibble::tibble(
        long = c(-150, 150, 150, -150),
        lat = c(-50, -50, 70, 70),
        group = 1
      )

    res <-
      plot_human_proxy_agreement_map(
        data_agreement = data_agreement,
        world_map = data_world
      )

    testthat::expect_s3_class(res, "ggplot")

    data_plot <-
      res[["data"]]

    testthat::expect_equal(base::nrow(data_plot), 4L)

    testthat::expect_equal(
      base::levels(dplyr::pull(data_plot, "agreement_class")),
      c("0 of 3", "1 of 3", "2 of 3", "3 of 3")
    )

    data_points <-
      ggplot2::layer_data(res, i = 2L)

    # Points are drawn in dataset_id order.
    testthat::expect_equal(
      dplyr::pull(data_points, "x"),
      c(-100, 20, 80, 10)
    )

    vec_fill <-
      base::toupper(dplyr::pull(data_points, "fill"))

    testthat::expect_equal(
      vec_fill[[1]],
      base::toupper(palette_predictors[["climate"]])
    )

    testthat::expect_equal(
      vec_fill[[4]],
      base::toupper(palette_predictors[["human"]])
    )

    testthat::expect_equal(vec_fill[[2]], vec_fill[[4]])
  }
)

testthat::test_that(
  "plot_human_proxy_agreement_map() keeps every class in the legend",
  {
    data_agreement <-
      tibble::tibble(
        dataset_id = c("rec_a", "rec_b", "rec_c"),
        long = c(-100, 20, 80),
        lat = c(45, -30, 40),
        n_proxies = 3L,
        n_human_dominant = c(0L, 3L, 3L)
      )

    data_world <-
      tibble::tibble(
        long = c(-150, 150, 150, -150),
        lat = c(-50, -50, 70, 70),
        group = 1
      )

    res <-
      plot_human_proxy_agreement_map(
        data_agreement = data_agreement,
        world_map = data_world
      )

    data_legend <-
      ggplot2::get_guide_data(res, aesthetic = "fill")

    testthat::expect_equal(
      base::as.character(dplyr::pull(data_legend, ".label")),
      c(
        "0 of 3 (n = 1)", "1 of 3 (n = 0)", "2 of 3 (n = 0)",
        "3 of 3 (n = 2)"
      )
    )

    vec_legend_fill <-
      base::as.character(dplyr::pull(data_legend, "fill"))

    testthat::expect_equal(base::length(base::unique(vec_legend_fill)), 4L)

    # Lightness rises with the count, so the classes stay ordered in
    #    greyscale.
    mat_rgb <-
      grDevices::col2rgb(vec_legend_fill) |>
      base::t()

    mat_lab <-
      grDevices::convertColor(
        color = mat_rgb / 255,
        from = "sRGB",
        to = "Lab"
      )

    vec_lightness <-
      mat_lab[, "L"]

    testthat::expect_true(base::all(base::diff(vec_lightness) > 0))
  }
)

testthat::test_that(
  "plot_human_proxy_agreement_map() handles a single proxy",
  {
    data_agreement <-
      tibble::tibble(
        dataset_id = "rec_a",
        long = 10,
        lat = 50,
        n_proxies = 1L,
        n_human_dominant = 1L
      )

    data_world <-
      tibble::tibble(
        long = c(-150, 150, 150, -150),
        lat = c(-50, -50, 70, 70),
        group = 1
      )

    res <-
      plot_human_proxy_agreement_map(
        data_agreement = data_agreement,
        world_map = data_world
      )

    testthat::expect_equal(
      base::levels(dplyr::pull(res[["data"]], "agreement_class")),
      c("0 of 1", "1 of 1")
    )
  }
)

testthat::test_that(
  "plot_human_proxy_agreement_map() validates its arguments",
  {
    data_agreement <-
      tibble::tibble(
        dataset_id = c("rec_a", "rec_b"),
        long = c(10, 20),
        lat = c(50, 40),
        n_proxies = 3L,
        n_human_dominant = c(0L, 2L)
      )

    data_world <-
      tibble::tibble(
        long = c(-150, 150, 150, -150),
        lat = c(-50, -50, 70, 70),
        group = 1
      )

    testthat::expect_error(
      plot_human_proxy_agreement_map(
        data_agreement = dplyr::select(data_agreement, -"lat"),
        world_map = data_world
      ),
      regexp = "columns"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_map(
        data_agreement = dplyr::mutate(data_agreement, n_proxies = c(3L, 2L)),
        world_map = data_world
      ),
      regexp = "n_proxies"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_map(
        data_agreement = dplyr::mutate(
          data_agreement,
          n_human_dominant = c(0L, 4L)
        ),
        world_map = data_world
      ),
      regexp = "n_human_dominant"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_map(
        data_agreement = dplyr::mutate(
          data_agreement,
          n_human_dominant = c(-1, 1.5)
        ),
        world_map = data_world
      ),
      regexp = "n_human_dominant"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_map(
        data_agreement = data_agreement,
        world_map = dplyr::select(data_world, -"group")
      ),
      regexp = "world_map"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_map(
        data_agreement = data_agreement,
        world_map = data_world,
        xlim = 10
      ),
      regexp = "xlim"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_map(
        data_agreement = data_agreement,
        world_map = data_world,
        ylim = c(80, -60)
      ),
      regexp = "ylim"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_map(
        data_agreement = base::as.list(data_agreement),
        world_map = data_world
      ),
      regexp = "data frame"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_map(
        data_agreement = dplyr::slice(data_agreement, 0L),
        world_map = data_world
      ),
      regexp = "rows"
    )

    testthat::expect_error(
      plot_human_proxy_agreement_map(
        data_agreement = data_agreement,
        world_map = base::as.list(data_world)
      ),
      regexp = "world_map"
    )
  }
)
