#' @title Plot the human-proxy outcome table
#' @description
#' Show the headline human-minus-climate balance and its 95 % interval for
#' every main human proxy and cell of the outcome table, coloured by outcome
#' class, with one panel per scale and window.
#' @param data_summary
#' Headline rows of the outcome table (`summary` of
#' `summarise_human_proxy_outcome_table()`) with columns `analysis`,
#' `human_proxy`, `gridded_support`, `age_window`, `record_set`, `estimate`,
#' `lwr_95`, `upr_95`, `outcome_class`, and
#' `class_changes_between_profiles`.
#' @param proxy_labels
#' Named character vector of displayed proxy names; its names select and
#' order the proxies (first on top).
#' @param proxy_shapes
#' Named numeric vector of point shapes; its names must include every proxy
#' of `proxy_labels`. Defaults to `shapes_human_proxies` from the project
#' configuration, so a proxy has the same shape in every figure.
#' @param analysis_labels
#' Named character vector of displayed scale names (panel rows).
#' @param window_labels
#' Named character vector of displayed window names (panel columns). The
#' default names no ages; callers add the common-cohort window from the
#' proxy configuration.
#' @return
#' A ggplot object. Points and interval lines are coloured by outcome class
#' (human: `palette_predictors[["human"]]`, climate:
#' `palette_predictors[["climate"]]`, mixed (interval includes zero):
#' `common_gray`).
#' Point shape shows the proxy (`proxy_shapes`), filling the record set
#' (filled: records shared by the three proxies, hollow: all records of the
#' run), and the interval line type the support of the gridded proxies
#' (solid: SPD buffer, dashed: 50 km radius). An asterisk marks cells whose
#' class changes between profiles.
#' @details
#' Rows of proxies not named in `proxy_labels` are dropped. Within each proxy
#' the four support and record-set variants are drawn at fixed vertical
#' offsets, so identical estimates never overlap.
#' @examples
#' \dontrun{
#' plot_human_proxy_outcome_table(outcome_summary)
#' }
plot_human_proxy_outcome_table <- function(
  data_summary,
  proxy_labels = c(
    spd = "Human presence (SPD)",
    kk10 = "Land use (KK10)",
    hyde_3_5_land_use = "Land use (HYDE)"
  ),
  proxy_shapes = shapes_human_proxies,
  analysis_labels = c(
    spatial_h1 = "Spatial H1 (among records)",
    temporal_h1 = "Temporal H1 (through time)"
  ),
  window_labels = c(
    native = "Native window of each proxy",
    common_cohort = "Common cohort"
  )
) {
  vec_required <-
    c(
      "analysis", "human_proxy", "gridded_support", "age_window",
      "record_set", "estimate", "lwr_95", "upr_95", "outcome_class",
      "class_changes_between_profiles"
    )

  assertthat::assert_that(
    is.data.frame(data_summary),
    all(vec_required %in% names(data_summary)),
    any(data_summary[["human_proxy"]] %in% names(proxy_labels)),
    is.character(proxy_labels),
    !is.null(names(proxy_labels)),
    is.character(analysis_labels),
    is.character(window_labels),
    msg = "Outcome-table plot inputs do not satisfy the contract."
  )

  assertthat::assert_that(
    is.numeric(proxy_shapes),
    !is.null(names(proxy_shapes)),
    all(names(proxy_labels) %in% names(proxy_shapes)),
    msg = "'proxy_shapes' must name a shape for every proxy of 'proxy_labels'."
  )

  # Fixed offsets keep the four support and record-set variants of a proxy
  #    apart even when their estimates are identical.
  data_variants <-
    tibble::tibble(
      gridded_support = c(
        "spd_buffer", "spd_buffer", "radius_50km", "radius_50km"
      ),
      record_set = c(
        "shared_records", "all_records", "shared_records", "all_records"
      ),
      support_label = c(
        "SPD buffer", "SPD buffer", "50 km radius", "50 km radius"
      ),
      variant_offset = c(0.27, 0.09, -0.09, -0.27)
    )

  vec_class_colours <-
    c(
      human = palette_predictors[["human"]],
      no_clear_dominance = common_gray,
      climate = palette_predictors[["climate"]]
    )

  data_plot <-
    data_summary |>
    dplyr::filter(.data[["human_proxy"]] %in% names(proxy_labels)) |>
    dplyr::inner_join(
      data_variants,
      by = c("gridded_support", "record_set")
    ) |>
    dplyr::mutate(
      proxy_position = match(.data[["human_proxy"]], rev(names(proxy_labels))),
      y_position = .data[["proxy_position"]] + .data[["variant_offset"]],
      analysis_label = factor(
        unname(analysis_labels[.data[["analysis"]]]),
        levels = unname(analysis_labels)
      ),
      window_label = factor(
        unname(window_labels[.data[["age_window"]]]),
        levels = unname(window_labels)
      ),
      support_label = factor(
        .data[["support_label"]],
        levels = c("SPD buffer", "50 km radius")
      ),
      # All records of a run are hollow, the shared records filled.
      point_fill = dplyr::if_else(
        .data[["record_set"]] == "all_records",
        "white",
        base::unname(vec_class_colours[.data[["outcome_class"]]])
      ),
      outcome_class = factor(
        .data[["outcome_class"]],
        levels = names(vec_class_colours)
      )
    )

  data_flags <-
    data_plot |>
    dplyr::filter(.data[["class_changes_between_profiles"]] %in% TRUE)

  res <-
    data_plot |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = .data[["estimate"]],
        y = .data[["y_position"]],
        colour = .data[["outcome_class"]]
      )
    ) +
    # Analysis labels sit on the left and proxy labels on the right, as in
    #    every human-proxy figure.
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data[["analysis_label"]]),
      cols = ggplot2::vars(.data[["window_label"]]),
      switch = "y"
    ) +
    ggplot2::scale_y_continuous(
      breaks = seq_along(proxy_labels),
      labels = rev(unname(proxy_labels)),
      limits = c(0.5, length(proxy_labels) + 0.5),
      expand = ggplot2::expansion(add = 0),
      position = "right"
    ) +
    ggplot2::scale_colour_manual(
      values = vec_class_colours,
      breaks = names(vec_class_colours),
      labels = c("Human", "Mixed", "Climate"),
      drop = FALSE
    ) +
    # Each proxy has its own shape; the y axis names the proxies.
    ggplot2::scale_shape_manual(values = proxy_shapes, guide = "none") +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_linetype_manual(
      values = c(`SPD buffer` = "solid", `50 km radius` = "dashed"),
      drop = FALSE
    ) +
    ggplot2::labs(
      x = stringr::str_c(
        "Human-minus-climate balance, zero-truncated, with 95 % interval\n",
        "(negative: climate dominates; positive: human dominates)"
      ),
      y = NULL,
      colour = "Outcome class",
      linetype = "Support of KK10 and HYDE 3.5",
      caption = stringr::str_c(
        "Filled points: units estimable for all three proxies (shared ",
        "records); hollow points: all records of the run.\n",
        "SPD is always at its buffer.\n",
        "* The class differs in the signed or exclude-negative profile."
      )
    ) +
    ggplot2::theme_classic(base_size = text_size) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "vertical",
      legend.title = ggplot2::element_text(size = text_size * 0.8),
      legend.text = ggplot2::element_text(size = text_size * 0.75),
      strip.background = ggplot2::element_blank(),
      strip.placement = "outside",
      strip.text = ggplot2::element_text(size = text_size * 0.85),
      strip.text.y.left = ggplot2::element_text(
        size = text_size * 0.85,
        angle = 0,
        hjust = 1,
        face = "bold"
      ),
      axis.title.x = ggplot2::element_text(size = text_size * 0.8),
      plot.caption = ggplot2::element_text(
        size = text_size * 0.7,
        colour = common_gray
      ),
      panel.grid.major.x = ggplot2::element_line(
        colour = colorspace::lighten(common_gray, amount = 0.8),
        linewidth = line_size
      ),
      panel.spacing = grid::unit(4, "mm")
    ) +
    ggplot2::guides(
      colour = ggplot2::guide_legend(order = 1),
      linetype = ggplot2::guide_legend(order = 2)
    ) +
    ggplot2::geom_hline(
      yintercept = seq_len(length(proxy_labels) - 1L) + 0.5,
      colour = colorspace::lighten(common_gray, amount = 0.6),
      linewidth = line_size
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
        xmax = .data[["upr_95"]],
        linetype = .data[["support_label"]]
      ),
      linewidth = line_size * 5
    ) +
    ggplot2::geom_point(
      mapping = ggplot2::aes(
        shape = .data[["human_proxy"]],
        fill = .data[["point_fill"]]
      ),
      size = point_size * 1.8,
      stroke = 0.6,
      show.legend = FALSE
    ) +
    ggplot2::geom_text(
      data = data_flags,
      mapping = ggplot2::aes(x = .data[["upr_95"]]),
      label = "*",
      hjust = -0.4,
      vjust = 0.75,
      size = text_size * 0.4,
      show.legend = FALSE
    )

  return(res)
}
