#' @title Plot the human-proxy balance of each continental group
#' @description
#' Show the human-minus-climate balance and its 95 % interval for every human
#' proxy in each continental group, or overall, for one scale, optionally
#' over ridgelines of the record balances behind each estimate.
#' @param data_group_metrics
#' Rows of `table_h1_proxy_group_metrics` for one scale and one cell, with
#' columns `human_proxy`, `aggregation_level` (`"overall"` or `"region"`),
#' `continental_group` (`"All"` for the overall rows), `estimate`, `lwr_95`,
#' `upr_95`, `n_units`, `interval_status`, and `outcome_class`. Each proxy
#' and group may appear at most once.
#' @param data_record_balances
#' Optional data frame of record balances with columns `human_proxy`,
#' `continental_group`, and `balance`, one row per record of the cell. When
#' `NULL` (default), no ridgelines are drawn.
#' @param proxy_labels
#' Named character vector of displayed proxy names; its names select and
#' order the proxies (first on top).
#' @param group_labels
#' Named character vector of displayed group names; its names select and
#' order the facet rows (first on top). The default draws the five
#' continental groups; the overall rows are drawn only when `"All"` is
#' named.
#' @param min_ridge_records
#' Integer, at least 2. A ridgeline is drawn only for a proxy and group with
#' at least this many record balances.
#' @param x_label
#' Character scalar title of the x axis, which names the measure.
#' @return
#' A ggplot object with one facet row per labelled group, empty when the
#' group has no row, and one y position per proxy. Overall points and
#' intervals are coloured by outcome class (human:
#' `palette_predictors[["human"]]`, climate:
#' `palette_predictors[["climate"]]`, no clear dominance: `common_gray`);
#' group points and intervals take the same colours by the side of zero of
#' their interval, by the rule of `classify_human_climate_outcome()` but as a
#' description only. Points without an interval or class are black. The
#' colour legend keeps all three colours and is drawn only when a coloured
#' point is drawn; it is titled "Outcome class" when every point is an
#' overall estimate and "95 % interval" (above zero, includes zero, below
#' zero) otherwise. Rows without
#' an interval (`interval_status` other than `"estimated"`) are drawn as
#' hollow points with a text label, `"n = <n_units>, too few"` for groups too
#' small to resample and `"not estimated"` otherwise; the label sits on the
#' side of its point that faces the middle of the panel. The point shapes
#' have no legend.
#' @details
#' Rows of proxies or groups not named in the labels are dropped, and rows
#' with a non-finite estimate are not drawn. The overall ridgeline of a proxy
#' pools its record balances from every group. Ridgelines share one
#' bandwidth, the mean of the `stats::bw.nrd0()` bandwidths of the drawn
#' proxy and group combinations, and one height scale across facet rows, so
#' their heights are comparable between groups. Facet rows and the room
#' above the top proxy do not depend on the data, so a spatial and a temporal
#' panel with the same labels line up when combined side by side.
#' @examples
#' \dontrun{
#' plot_human_proxy_group_forest(
#'   data_group_metrics = data_spatial_groups,
#'   data_record_balances = data_record_balances
#' )
#' }
plot_human_proxy_group_forest <- function(
  data_group_metrics,
  data_record_balances = NULL,
  proxy_labels = c(
    spd = "SPD",
    kk10 = "KK10",
    hyde_3_5_land_use = "HYDE 3.5 land use"
  ),
  group_labels = c(
    `North America` = "North America",
    `Latin America` = "Central & South America",
    Europe = "Europe",
    Asia = "Asia",
    Oceania = "Oceania"
  ),
  min_ridge_records = 10L,
  x_label = "Human-minus-climate balance, zero-truncated, with 95 % interval"
) {
  vec_required <-
    c(
      "human_proxy", "aggregation_level", "continental_group", "estimate",
      "lwr_95", "upr_95", "n_units", "interval_status", "outcome_class"
    )

  assertthat::assert_that(
    is.data.frame(data_group_metrics),
    all(vec_required %in% names(data_group_metrics)),
    any(data_group_metrics[["human_proxy"]] %in% names(proxy_labels)),
    is.character(proxy_labels),
    !is.null(names(proxy_labels)),
    is.character(group_labels),
    !is.null(names(group_labels)),
    is.numeric(min_ridge_records),
    length(min_ridge_records) == 1L,
    isTRUE(min_ridge_records >= 2),
    is.character(x_label),
    length(x_label) == 1L,
    msg = "Group forest plot inputs do not satisfy the contract."
  )

  if (
    !is.null(data_record_balances)
  ) {
    assertthat::assert_that(
      is.data.frame(data_record_balances),
      all(
        c("human_proxy", "continental_group", "balance") %in%
          names(data_record_balances)
      ),
      msg = stringr::str_c(
        "Record balances need columns human_proxy, continental_group and ",
        "balance."
      )
    )
  }

  vec_class_colours <-
    c(
      human = palette_predictors[["human"]],
      no_clear_dominance = common_gray,
      climate = palette_predictors[["climate"]],
      not_classified = "black"
    )

  data_selected <-
    data_group_metrics |>
    dplyr::filter(
      .data[["human_proxy"]] %in% names(proxy_labels),
      .data[["continental_group"]] %in% names(group_labels)
    )

  assertthat::assert_that(
    !anyDuplicated(
      dplyr::select(
        data_selected,
        dplyr::all_of(c("human_proxy", "continental_group"))
      )
    ),
    msg = "Group forest plot needs one row per proxy and group."
  )

  vec_proxy_levels <-
    proxy_labels[
      names(proxy_labels) %in% data_selected[["human_proxy"]]
    ] |>
    unname()

  # An overall point takes its outcome class; a group point takes the side
  #    of zero of its interval, by the same rule but only as a description.
  data_plot <-
    data_selected |>
    dplyr::mutate(
      proxy_label = factor(
        unname(proxy_labels[.data[["human_proxy"]]]),
        levels = rev(vec_proxy_levels)
      ),
      group_label = factor(
        unname(group_labels[.data[["continental_group"]]]),
        levels = unname(group_labels)
      ),
      point_role = dplyr::case_when(
        .data[["aggregation_level"]] == "overall" ~ .data[["outcome_class"]],
        .data[["interval_status"]] == "estimated" ~
          classify_human_climate_outcome(
            lwr = .data[["lwr_95"]],
            upr = .data[["upr_95"]]
          ),
        .default = NA_character_
      ) |>
        dplyr::coalesce("not_classified") |>
        factor(levels = names(vec_class_colours)),
      has_interval = factor(
        dplyr::if_else(
          .data[["interval_status"]] == "estimated",
          "With 95 % interval",
          "Without interval"
        ),
        levels = c("With 95 % interval", "Without interval")
      ),
      point_label = dplyr::case_when(
        .data[["interval_status"]] == "estimated" ~ NA_character_,
        .data[["interval_status"]] == "too_few_units" ~
          stringr::str_c("n = ", .data[["n_units"]], ", too few"),
        .default = "not estimated"
      )
    )

  data_points <-
    data_plot |>
    dplyr::filter(is.finite(.data[["estimate"]]))

  # The colour legend is drawn only when coloured points are drawn, and keeps
  #    all three colours so legends agree between figures. It names outcome
  #    classes only when every point is an overall estimate.
  is_classified <-
    any(dplyr::pull(data_points, "point_role") != "not_classified")

  is_overall_only <-
    all(dplyr::pull(data_points, "aggregation_level") == "overall")

  vec_colour_breaks <-
    c("human", "no_clear_dominance", "climate")

  vec_colour_labels <-
    if (
      isTRUE(is_overall_only)
    ) {
      c("Human", "No clear dominance", "Climate")
    } else {
      c("Above zero (human)", "Includes zero", "Below zero (climate)")
    }

  text_colour_title <-
    if (
      isTRUE(is_overall_only)
    ) {
      "Outcome class"
    } else {
      "95 % interval"
    }

  data_intervals <-
    data_points |>
    dplyr::filter(
      .data[["interval_status"]] == "estimated",
      is.finite(.data[["lwr_95"]]),
      is.finite(.data[["upr_95"]])
    )

  data_ridges <-
    tibble::tibble(
      human_proxy = character(),
      continental_group = character(),
      balance = numeric()
    )

  if (
    !is.null(data_record_balances)
  ) {
    # The overall ridge of a proxy pools its records from every group.
    data_ridges <-
      dplyr::bind_rows(
        data_record_balances |>
          dplyr::mutate(continental_group = "All"),
        data_record_balances
      ) |>
      dplyr::filter(
        .data[["human_proxy"]] %in% names(proxy_labels),
        .data[["continental_group"]] %in% names(group_labels),
        is.finite(.data[["balance"]])
      ) |>
      dplyr::add_count(
        .data[["human_proxy"]],
        .data[["continental_group"]],
        name = "n_records"
      ) |>
      dplyr::filter(.data[["n_records"]] >= min_ridge_records) |>
      dplyr::mutate(
        proxy_label = factor(
          unname(proxy_labels[.data[["human_proxy"]]]),
          levels = rev(vec_proxy_levels)
        ),
        group_label = factor(
          unname(group_labels[.data[["continental_group"]]]),
          levels = unname(group_labels)
        )
      ) |>
      dplyr::filter(!is.na(.data[["proxy_label"]]))
  }

  is_ridged <-
    nrow(data_ridges) > 0L

  vec_density_range <- NULL

  if (
    isTRUE(is_ridged)
  ) {
    # One bandwidth for all ridges keeps their smoothness comparable.
    value_bandwidth <-
      data_ridges |>
      dplyr::summarise(
        bandwidth = stats::bw.nrd0(.data[["balance"]]),
        .by = dplyr::all_of(c("human_proxy", "continental_group"))
      ) |>
      dplyr::pull("bandwidth") |>
      mean()

    # A fixed density range and one height scale for all facet rows keep
    #    ridges comparable across groups and spare ggridges from computing
    #    either for facet rows without ridges, which would warn.
    vec_density_range <-
      range(data_ridges[["balance"]]) +
      c(-3, 3) * value_bandwidth
  }

  # A label goes on the side of its point facing the middle of the panel,
  #    so it is not cut at the panel edge.
  value_x_middle <-
    c(
      data_points[["estimate"]],
      data_intervals[["lwr_95"]],
      data_intervals[["upr_95"]],
      vec_density_range
    ) |>
    range() |>
    mean()

  data_point_labels <-
    data_points |>
    dplyr::filter(!is.na(.data[["point_label"]])) |>
    dplyr::mutate(
      label_hjust = dplyr::if_else(
        .data[["estimate"]] > value_x_middle,
        1.2,
        -0.2
      )
    )

  res <-
    data_plot |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = .data[["estimate"]],
        y = .data[["proxy_label"]]
      )
    ) +
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data[["group_label"]]),
      drop = FALSE
    ) +
    # The room for ridges above the top proxy is kept without ridges too, so
    #    the rows of a spatial and a temporal panel line up side by side.
    ggplot2::scale_y_discrete(
      limits = rev(vec_proxy_levels),
      expand = ggplot2::expansion(add = c(0.5, 1.1))
    ) +
    ggplot2::scale_colour_manual(
      values = vec_class_colours,
      breaks = vec_colour_breaks,
      labels = vec_colour_labels,
      drop = FALSE,
      guide = if (isTRUE(is_classified)) "legend" else "none"
    ) +
    # Points without an interval are labelled in the panel instead.
    ggplot2::scale_shape_manual(
      values = c(`With 95 % interval` = 16, `Without interval` = 1),
      drop = FALSE,
      guide = "none"
    ) +
    ggplot2::labs(
      x = x_label,
      y = NULL,
      colour = text_colour_title
    ) +
    ggplot2::theme_classic(base_size = text_size) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "vertical",
      legend.title = ggplot2::element_text(size = text_size * 0.8),
      legend.text = ggplot2::element_text(size = text_size * 0.75),
      strip.background = ggplot2::element_blank(),
      strip.text.y = ggplot2::element_text(
        size = text_size * 0.85,
        angle = 0,
        hjust = 0
      ),
      axis.title.x = ggplot2::element_text(size = text_size * 0.8),
      panel.grid.major.x = ggplot2::element_line(
        colour = colorspace::lighten(common_gray, amount = 0.8),
        linewidth = line_size
      ),
      panel.spacing = grid::unit(2, "mm")
    )

  if (
    isTRUE(is_ridged)
  ) {
    res <-
      res +
      ggridges::geom_density_ridges(
        data = data_ridges,
        mapping = ggplot2::aes(
          x = .data[["balance"]],
          y = .data[["proxy_label"]],
          group = .data[["proxy_label"]]
        ),
        inherit.aes = FALSE,
        bandwidth = value_bandwidth,
        from = vec_density_range[1],
        to = vec_density_range[2],
        scale = 0.85,
        panel_scaling = FALSE,
        rel_min_height = 0.005,
        fill = colorspace::lighten(common_gray, amount = 0.85),
        colour = colorspace::lighten(common_gray, amount = 0.5),
        linewidth = line_size
      )
  }

  res <-
    res +
    ggplot2::geom_vline(
      xintercept = 0,
      colour = common_gray,
      linetype = "dashed",
      linewidth = line_size * 3
    ) +
    ggplot2::geom_linerange(
      data = data_intervals,
      mapping = ggplot2::aes(
        xmin = .data[["lwr_95"]],
        xmax = .data[["upr_95"]],
        colour = .data[["point_role"]]
      ),
      linewidth = line_size * 5,
      show.legend = FALSE
    ) +
    ggplot2::geom_point(
      data = data_points,
      mapping = ggplot2::aes(
        colour = .data[["point_role"]],
        shape = .data[["has_interval"]]
      ),
      size = point_size * 1.6,
      stroke = 0.6,
      # Every class keeps its key, so legends agree between figures even
      #    when a class is absent.
      show.legend = TRUE
    ) +
    ggplot2::geom_text(
      data = data_point_labels,
      mapping = ggplot2::aes(
        label = .data[["point_label"]],
        hjust = .data[["label_hjust"]]
      ),
      size = text_size * 0.22,
      colour = common_gray,
      show.legend = FALSE
    )

  return(res)
}
