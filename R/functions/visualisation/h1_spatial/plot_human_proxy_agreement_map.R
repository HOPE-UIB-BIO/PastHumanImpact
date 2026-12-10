#' @title Map how many human proxies make each record human-dominant
#' @description
#' Draw one point per record on a world map, coloured by the number of human
#' proxies whose spatial H1 run gives the record a larger zero-truncated human
#' than climate share.
#' @param data_agreement
#' Data frame with one row per record and columns `dataset_id`, `long`,
#' `lat`, `n_proxies`, and `n_human_dominant`, as returned by
#' `aggregate_human_proxy_record_agreement()`. `n_proxies` must be the same
#' positive whole number in every row, and `n_human_dominant` a whole number
#' between 0 and `n_proxies`.
#' @param world_map
#' Polygon table of the basemap with columns `long`, `lat`, and `group`, for
#' example `ggplot2::map_data("world")`.
#' @param xlim
#' Numeric vector of length two; the displayed longitude range.
#' @param ylim
#' Numeric vector of length two; the displayed latitude range.
#' @return
#' A ggplot object. Its data hold one row per record, with the factor
#' `agreement_class` whose levels run from `"0 of <n>"` to `"<n> of <n>"`;
#' every level is kept in the legend, even when no record falls into it, and
#' its legend label adds the number of records.
#' @details
#' The colours run in `n_proxies + 1` steps from the climate colour
#' (`palette_predictors[["climate"]]`, no proxy human-dominant) to the human
#' colour (`palette_predictors[["human"]]`, every proxy human-dominant),
#' interpolated in CIE Lab space. The scale has no white midpoint, because a
#' count has no signed zero; lightness rises with the count, so the classes
#' stay ordered in greyscale. Points are drawn in `dataset_id` order with a
#' thin white outline, so overlapping records stay visible without favouring
#' any class. The basemap is light grey.
#' @examples
#' \dontrun{
#' plot_human_proxy_agreement_map(
#'   data_agreement = data_agreement,
#'   world_map = ggplot2::map_data("world")
#' )
#' }
plot_human_proxy_agreement_map <- function(
  data_agreement,
  world_map,
  xlim = c(-170, 180),
  ylim = c(-60, 80)
) {
  vec_required_columns <-
    c("dataset_id", "long", "lat", "n_proxies", "n_human_dominant")

  assertthat::assert_that(
    is.data.frame(data_agreement),
    msg = "'data_agreement' must be a data frame."
  )

  assertthat::assert_that(
    all(vec_required_columns %in% names(data_agreement)),
    nrow(data_agreement) > 0L,
    msg = stringr::str_c(
      "'data_agreement' must have rows and the columns ",
      stringr::str_c(vec_required_columns, collapse = ", "),
      "."
    )
  )

  vec_n_proxies <-
    data_agreement[["n_proxies"]]

  assertthat::assert_that(
    is.numeric(vec_n_proxies),
    all(is.finite(vec_n_proxies)),
    length(unique(vec_n_proxies)) == 1L,
    all(vec_n_proxies >= 1),
    all(vec_n_proxies == round(vec_n_proxies)),
    msg = "'n_proxies' must be one positive whole number shared by all rows."
  )

  vec_n_human_dominant <-
    data_agreement[["n_human_dominant"]]

  assertthat::assert_that(
    is.numeric(vec_n_human_dominant),
    all(is.finite(vec_n_human_dominant)),
    all(vec_n_human_dominant == round(vec_n_human_dominant)),
    all(vec_n_human_dominant >= 0),
    all(vec_n_human_dominant <= vec_n_proxies),
    msg = "'n_human_dominant' must be whole numbers from 0 to 'n_proxies'."
  )

  assertthat::assert_that(
    is.data.frame(world_map),
    all(c("long", "lat", "group") %in% names(world_map)),
    msg = "'world_map' must be a data frame with columns long, lat, and group."
  )

  assertthat::assert_that(
    is.numeric(xlim),
    length(xlim) == 2L,
    all(is.finite(xlim)),
    xlim[[1]] < xlim[[2]],
    msg = "'xlim' must be two increasing finite longitudes."
  )

  assertthat::assert_that(
    is.numeric(ylim),
    length(ylim) == 2L,
    all(is.finite(ylim)),
    ylim[[1]] < ylim[[2]],
    msg = "'ylim' must be two increasing finite latitudes."
  )

  n_proxies <-
    base::as.integer(vec_n_proxies[[1]])

  vec_class_levels <-
    stringr::str_c(
      base::seq.int(
        from = 0L,
        to = n_proxies
      ),
      " of ",
      n_proxies
    )

  # The end classes take the canonical climate and human colours exactly;
  #    the classes between them are interpolated in CIE Lab space, so
  #    lightness rises steadily from the dark teal to the light gold.
  vec_interior_steps <-
    base::seq(
      from = 0,
      to = 1,
      length.out = n_proxies + 1L
    )[
      -c(1L, n_proxies + 1L)
    ]

  vec_class_colours <-
    c(
      palette_predictors[["climate"]],
      scales::seq_gradient_pal(
        low = palette_predictors[["climate"]],
        high = palette_predictors[["human"]],
        space = "Lab"
      )(vec_interior_steps),
      palette_predictors[["human"]]
    ) |>
    rlang::set_names(vec_class_levels)

  # Drawing in dataset_id order favours no class where points overlap.
  data_plot <-
    data_agreement |>
    dplyr::arrange(.data[["dataset_id"]]) |>
    dplyr::mutate(
      agreement_class = factor(
        stringr::str_c(
          base::as.integer(.data[["n_human_dominant"]]),
          " of ",
          n_proxies
        ),
        levels = vec_class_levels
      )
    )

  vec_class_counts <-
    data_plot |>
    dplyr::count(.data[["agreement_class"]], .drop = FALSE) |>
    dplyr::pull("n")

  vec_legend_labels <-
    stringr::str_c(vec_class_levels, " (n = ", vec_class_counts, ")") |>
    rlang::set_names(vec_class_levels)

  res <-
    ggplot2::ggplot(
      data = data_plot,
      mapping = ggplot2::aes(
        x = .data[["long"]],
        y = .data[["lat"]]
      )
    ) +
    ggplot2::scale_fill_manual(
      values = vec_class_colours,
      limits = vec_class_levels,
      breaks = vec_class_levels,
      labels = vec_legend_labels,
      drop = FALSE
    ) +
    ggplot2::coord_quickmap(
      xlim = xlim,
      ylim = ylim,
      expand = FALSE
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        nrow = 1L,
        title.position = "top",
        override.aes = list(size = point_size * 3)
      )
    ) +
    ggplot2::labs(
      x = NULL,
      y = NULL,
      fill = stringr::str_c(
        "Human proxies with a larger zero-truncated human than climate ",
        "share"
      )
    ) +
    ggplot2::theme_void(base_size = text_size) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.title = ggplot2::element_text(
        size = text_size,
        colour = common_gray
      ),
      legend.text = ggplot2::element_text(
        size = text_size * 0.9,
        colour = common_gray
      ),
      panel.border = ggplot2::element_rect(
        fill = NA,
        colour = common_gray,
        linewidth = line_size
      ),
      plot.margin = ggplot2::margin(
        t = 2,
        r = 2,
        b = 2,
        l = 2,
        unit = "mm"
      )
    ) +
    ggplot2::geom_polygon(
      data = world_map,
      mapping = ggplot2::aes(
        x = .data[["long"]],
        y = .data[["lat"]],
        group = .data[["group"]]
      ),
      fill = "grey90",
      colour = NA,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_point(
      mapping = ggplot2::aes(fill = .data[["agreement_class"]]),
      shape = 21,
      colour = "white",
      stroke = 0.15,
      size = point_size * 1.4,
      show.legend = TRUE
    )

  return(res)
}
