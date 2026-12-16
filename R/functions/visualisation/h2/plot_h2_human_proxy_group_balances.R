#' @title Plot the H2 human-minus-climate balance of every group
#' @description
#' Draw the zero-truncated human-minus-climate balance of every H2 group
#' (one region within one continental group) of the H2 human-proxy runs,
#' per continental group, window, and human proxy, as a descriptive
#' companion to the pooled H2 estimate.
#' @param data_group_balances
#' Data frame with one row per group and run and the columns `human_proxy`,
#' `age_window`, `continental_group`, `balance` (within -1 and 1), and
#' `weight` (non-negative, the weight of the group in the pooled estimate).
#' @param proxy_labels
#' Named character vector of displayed proxy names; its names select and
#' order the proxies (first on top).
#' @param window_labels
#' Named character vector of displayed window names; its names select and
#' order the facet columns.
#' @param group_labels
#' Named character vector of displayed continental-group names; its names
#' select and order the facet rows (first on top). Default:
#' `region_labeller`.
#' @param x_label
#' Character scalar title of the x axis, which names the measure.
#' @return
#' A ggplot object with one facet row per labelled continental group, empty
#' when the group has no row, one facet column per labelled window, and one
#' y position per proxy. Its data hold `proxy_label` (factor, the first
#' labelled proxy as the last level so it is drawn on top). Points are
#' filled on a signed scale from the climate colour
#' (`palette_predictors[["climate"]]`) at -1 through white at zero to the
#' human colour (`palette_predictors[["human"]]`) at 1, and their area is
#' proportional to `weight`.
#' @details
#' Rows of proxies, windows, or groups not named in the labels are dropped.
#' Points are jittered vertically within their proxy row with the project
#' seed `set_seed` from the configuration, so the figure is reproducible;
#' their x positions are not moved. The plot carries no interval: the
#' groups of one continental group are too few to resample.
#' @examples
#' \dontrun{
#' plot_h2_human_proxy_group_balances(
#'   data_group_balances = data_h2_group_balances
#' )
#' }
plot_h2_human_proxy_group_balances <- function(
  data_group_balances,
  proxy_labels = c(
    spd = "Human presence (SPD)",
    kk10 = "Land use (KK10)",
    hyde_3_5_land_use = "Land use (HYDE)"
  ),
  window_labels = c(
    native = "Native window",
    common_cohort = "Common cohort"
  ),
  group_labels = region_labeller,
  x_label = "Group balance, human minus climate, zero-truncated"
) {
  vec_required <-
    c("human_proxy", "age_window", "continental_group", "balance", "weight")

  assertthat::assert_that(
    is.data.frame(data_group_balances),
    all(vec_required %in% names(data_group_balances)),
    is.character(proxy_labels),
    !is.null(names(proxy_labels)),
    is.character(window_labels),
    !is.null(names(window_labels)),
    is.character(group_labels),
    !is.null(names(group_labels)),
    is.character(x_label),
    length(x_label) == 1L,
    msg = "H2 group balance plot inputs are not valid."
  )

  vec_balance <-
    dplyr::pull(data_group_balances, "balance")

  vec_weight <-
    dplyr::pull(data_group_balances, "weight")

  assertthat::assert_that(
    is.numeric(vec_balance),
    all(is.finite(vec_balance)),
    all(vec_balance >= -1),
    all(vec_balance <= 1),
    is.numeric(vec_weight),
    all(is.finite(vec_weight)),
    all(vec_weight >= 0),
    msg = "H2 group balance plot inputs are not valid."
  )

  data_plot <-
    data_group_balances |>
    dplyr::filter(
      .data[["human_proxy"]] %in% names(proxy_labels),
      .data[["age_window"]] %in% names(window_labels),
      .data[["continental_group"]] %in% names(group_labels)
    ) |>
    dplyr::mutate(
      proxy_label = factor(
        unname(proxy_labels[.data[["human_proxy"]]]),
        levels = base::rev(unname(proxy_labels))
      ),
      window_label = factor(
        unname(window_labels[.data[["age_window"]]]),
        levels = unname(window_labels)
      ),
      group_label = factor(
        unname(group_labels[.data[["continental_group"]]]),
        levels = unname(group_labels)
      )
    )

  res <-
    data_plot |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = .data[["balance"]],
        y = .data[["proxy_label"]]
      )
    ) +
    # Group labels sit on the left and proxy labels on the right, as in
    #    every human-proxy figure.
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data[["group_label"]]),
      cols = ggplot2::vars(.data[["window_label"]]),
      switch = "y",
      drop = FALSE
    ) +
    ggplot2::scale_x_continuous(
      limits = c(-1, 1),
      breaks = base::seq(from = -1, to = 1, by = 0.5),
      labels = scales::label_number(
        accuracy = 0.1,
        style_negative = "minus"
      )
    ) +
    # Proxy labels on the right leave the left to the group labels.
    ggplot2::scale_y_discrete(drop = FALSE, position = "right") +
    ggplot2::scale_fill_gradient2(
      low = palette_predictors[["climate"]],
      mid = "white",
      high = palette_predictors[["human"]],
      midpoint = 0,
      limits = c(-1, 1),
      guide = "none"
    ) +
    ggplot2::scale_size_area(max_size = point_size * 4) +
    ggplot2::labs(
      x = x_label,
      y = NULL,
      size = "Weight of the group in the pooled estimate"
    ) +
    ggplot2::theme_classic(base_size = text_size) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.title = ggplot2::element_text(
        size = text_size * 0.8,
        colour = common_gray
      ),
      legend.text = ggplot2::element_text(
        size = text_size * 0.75,
        colour = common_gray
      ),
      strip.background = ggplot2::element_blank(),
      strip.placement = "outside",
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
      panel.spacing = grid::unit(2, "mm")
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      colour = common_gray,
      linetype = "dashed",
      linewidth = line_size * 3
    ) +
    ggplot2::geom_point(
      mapping = ggplot2::aes(
        fill = .data[["balance"]],
        size = .data[["weight"]]
      ),
      shape = 21,
      colour = common_gray,
      stroke = 0.3,
      alpha = 0.9,
      position = ggplot2::position_jitter(
        width = 0,
        height = 0.2,
        seed = set_seed
      )
    )

  return(res)
}
