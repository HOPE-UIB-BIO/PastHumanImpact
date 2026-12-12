#' @title Plot an overview of the human-proxy outcome cells
#' @description
#' Show the headline human-minus-climate balance and its 95 % interval of
#' every outcome cell, coloured by outcome class, with the flags of cells
#' whose class is not stable printed beside the interval. Analyses are the
#' outer row labels on the left, proxies the rows within each analysis
#' (labelled on the right), and windows the panel columns, as in the other
#' human-proxy figures.
#' @param data_outcomes
#' Data frame with one row per analysis, proxy, and window, and the columns
#' `analysis`, `human_proxy`, `age_window`, `estimate`, `lwr_95`, `upr_95`
#' (numeric), `outcome_class` (`human`, `climate`, or
#' `no_clear_dominance`), and `flag_text` (character; the flags to print,
#' `""` for none).
#' @param analysis_labels
#' Named character vector of displayed analysis names (outer row labels);
#' its names select and order the analyses, top to bottom.
#' @param proxy_labels
#' Named character vector of displayed proxy names; its names select and
#' order the proxies within each analysis, top to bottom.
#' @param proxy_shapes
#' Named numeric vector of point shapes; its names must include every proxy
#' of `proxy_labels`. Defaults to `shapes_human_proxies` from the project
#' configuration, so a proxy has the same shape in every figure.
#' @param window_labels
#' Named character vector of displayed window names (panel columns); its
#' names select and order the windows.
#' @param x_label
#' Character scalar; the title of the x axis.
#' @return
#' A ggplot object. Its data hold the selected rows with the factors
#' `analysis_label`, `proxy_label` (levels reversed, so the first proxy is
#' on top), `window_label`, and `outcome_class`. Layers: the zero line, the
#' intervals, the points, and the flag labels (only for rows with flags).
#' @details
#' Each point has the shape of its proxy, filled with its class colour.
#' Points and intervals are coloured by outcome class (human:
#' `palette_predictors[["human"]]`, climate:
#' `palette_predictors[["climate"]]`, no clear dominance: `common_gray`).
#' All panels share one x axis, so balances can be compared across
#' analyses. Flag labels start just right of the upper interval bound. The
#' colour legend shows interval lines, so its keys do not look like the
#' shape of any proxy.
#' @examples
#' \dontrun{
#' plot_human_proxy_outcome_overview(data_outcomes = data_outcome_display)
#' }
plot_human_proxy_outcome_overview <- function(
  data_outcomes,
  analysis_labels = c(
    spatial_h1 = "Spatial H1",
    temporal_h1 = "Temporal H1",
    h2 = "H2"
  ),
  proxy_labels = c(
    spd = "SPD",
    kk10 = "KK10 land use",
    hyde_3_5_land_use = "HYDE 3.5 land use"
  ),
  proxy_shapes = shapes_human_proxies,
  window_labels = c(
    common_cohort = "Common cohort (main)",
    native = "Native window (extension)"
  ),
  x_label = "Human-minus-climate balance, zero-truncated"
) {
  vec_required <-
    c(
      "analysis", "human_proxy", "age_window", "estimate", "lwr_95",
      "upr_95", "outcome_class", "flag_text"
    )

  vec_classes <-
    c("human", "no_clear_dominance", "climate")

  assertthat::assert_that(
    is.data.frame(data_outcomes),
    msg = "'data_outcomes' must be a data frame."
  )

  assertthat::assert_that(
    all(vec_required %in% names(data_outcomes)),
    msg = stringr::str_c(
      "'data_outcomes' must have the columns ",
      stringr::str_c(vec_required, collapse = ", "),
      "."
    )
  )

  assertthat::assert_that(
    is.numeric(data_outcomes[["estimate"]]),
    is.numeric(data_outcomes[["lwr_95"]]),
    is.numeric(data_outcomes[["upr_95"]]),
    msg = "'estimate', 'lwr_95', and 'upr_95' must be numeric."
  )

  assertthat::assert_that(
    all(data_outcomes[["outcome_class"]] %in% vec_classes),
    msg = stringr::str_c(
      "'outcome_class' must be one of ",
      stringr::str_c(vec_classes, collapse = ", "),
      "."
    )
  )

  assertthat::assert_that(
    is.character(data_outcomes[["flag_text"]]),
    !anyNA(data_outcomes[["flag_text"]]),
    msg = "'flag_text' must be a character column without missing values."
  )

  n_duplicated <-
    data_outcomes |>
    dplyr::count(
      .data[["analysis"]],
      .data[["human_proxy"]],
      .data[["age_window"]]
    ) |>
    dplyr::filter(.data[["n"]] > 1L) |>
    nrow()

  assertthat::assert_that(
    n_duplicated == 0L,
    msg = "'data_outcomes' must have one row per analysis, proxy, and window."
  )

  assertthat::assert_that(
    is.character(analysis_labels),
    !is.null(names(analysis_labels)),
    is.character(proxy_labels),
    !is.null(names(proxy_labels)),
    is.character(window_labels),
    !is.null(names(window_labels)),
    msg = stringr::str_c(
      "'analysis_labels', 'proxy_labels', and 'window_labels' must be ",
      "named character vectors."
    )
  )

  assertthat::assert_that(
    assertthat::is.string(x_label),
    msg = "'x_label' must be one character string."
  )

  assertthat::assert_that(
    is.numeric(proxy_shapes),
    !is.null(names(proxy_shapes)),
    all(names(proxy_labels) %in% names(proxy_shapes)),
    msg = "'proxy_shapes' must name a shape for every proxy of 'proxy_labels'."
  )

  vec_class_colours <-
    c(
      human = palette_predictors[["human"]],
      no_clear_dominance = common_gray,
      climate = palette_predictors[["climate"]]
    )

  data_plot <-
    data_outcomes |>
    dplyr::mutate(
      dplyr::across(
        .cols = dplyr::all_of(c("analysis", "human_proxy", "age_window")),
        .fns = base::as.character
      )
    ) |>
    dplyr::filter(
      .data[["analysis"]] %in% names(analysis_labels),
      .data[["human_proxy"]] %in% names(proxy_labels),
      .data[["age_window"]] %in% names(window_labels)
    ) |>
    dplyr::mutate(
      analysis_label = factor(
        base::unname(analysis_labels[.data[["analysis"]]]),
        levels = base::unname(analysis_labels)
      ),
      proxy_label = factor(
        base::unname(proxy_labels[.data[["human_proxy"]]]),
        levels = base::rev(base::unname(proxy_labels))
      ),
      window_label = factor(
        base::unname(window_labels[.data[["age_window"]]]),
        levels = base::unname(window_labels)
      ),
      outcome_class = factor(
        .data[["outcome_class"]],
        levels = vec_classes
      )
    )

  # The flags start a small, fixed distance right of the upper bound.
  x_span <-
    base::diff(
      base::range(c(data_plot[["lwr_95"]], data_plot[["upr_95"]], 0))
    )

  data_flags <-
    data_plot |>
    dplyr::filter(.data[["flag_text"]] != "") |>
    dplyr::mutate(
      label_x = .data[["upr_95"]] + 0.03 * x_span
    )

  res <-
    data_plot |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = .data[["estimate"]],
        y = .data[["proxy_label"]],
        colour = .data[["outcome_class"]]
      )
    ) +
    # Analysis labels sit on the left and proxy labels on the right, as the
    #    continental-group and proxy labels do in the other human-proxy
    #    figures.
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data[["analysis_label"]]),
      cols = ggplot2::vars(.data[["window_label"]]),
      switch = "y"
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      colour = common_gray,
      linetype = "dashed",
      linewidth = line_size * 3
    ) +
    ggplot2::geom_linerange(
      mapping = ggplot2::aes(
        xmin = .data[["lwr_95"]],
        xmax = .data[["upr_95"]]
      ),
      linewidth = line_size * 8
    ) +
    ggplot2::geom_point(
      mapping = ggplot2::aes(
        shape = .data[["human_proxy"]],
        fill = .data[["outcome_class"]]
      ),
      size = point_size * 2.2,
      show.legend = FALSE
    ) +
    ggplot2::geom_text(
      data = data_flags,
      mapping = ggplot2::aes(
        x = .data[["label_x"]],
        label = .data[["flag_text"]]
      ),
      hjust = 0,
      size = text_size * 0.28,
      colour = common_gray,
      show.legend = FALSE
    ) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0.05, 0.2))
    ) +
    # Proxy labels on the right leave the left to the analysis labels.
    ggplot2::scale_y_discrete(position = "right") +
    ggplot2::scale_colour_manual(
      values = vec_class_colours,
      breaks = vec_classes,
      labels = c("Human", "No clear dominance", "Climate"),
      drop = FALSE
    ) +
    ggplot2::scale_fill_manual(
      values = vec_class_colours,
      guide = "none"
    ) +
    ggplot2::scale_shape_manual(
      values = proxy_shapes,
      guide = "none"
    ) +
    ggplot2::labs(
      x = x_label,
      y = NULL,
      colour = "Outcome class"
    ) +
    ggplot2::theme_classic(base_size = text_size) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.title = ggplot2::element_text(size = text_size * 0.8),
      legend.text = ggplot2::element_text(size = text_size * 0.75),
      strip.background = ggplot2::element_blank(),
      strip.placement = "outside",
      strip.text.x = ggplot2::element_text(size = text_size * 0.85),
      strip.text.y.left = ggplot2::element_text(
        size = text_size * 0.85,
        angle = 0,
        hjust = 1,
        face = "bold"
      ),
      axis.title.x = ggplot2::element_text(size = text_size * 0.8),
      panel.grid.major.x = ggplot2::element_line(
        colour = colorspace::lighten(common_gray, amount = 0.8),
        linewidth = line_size
      ),
      panel.spacing = grid::unit(3, "mm")
    )

  return(res)
}
