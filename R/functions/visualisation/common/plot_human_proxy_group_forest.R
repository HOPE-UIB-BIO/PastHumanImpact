#' @title Plot the human-proxy balance of each continental group
#' @description
#' Show the human-minus-climate balance and its 95 % interval for every human
#' proxy in each continental group, or overall, for one scale, optionally
#' over ridgelines of the record balances behind each estimate.
#' @param data_group_metrics
#' Rows of `table_h1_proxy_group_metrics` for one scale and one cell, with
#' columns `human_proxy`, `aggregation_level` (`"overall"` or
#' `"continental_group"`), `continental_group` (`"All"` for the overall
#' rows), `estimate`, `lwr_95`, `upr_95`, `n_units`, `interval_status`, and
#' `outcome_class`. Each proxy and group may appear at most once.
#' @param data_record_balances
#' Optional data frame of record balances with columns `human_proxy`,
#' `continental_group`, and `balance`, one row per record of the cell. When
#' `NULL` (default), no ridgelines are drawn.
#' @param proxy_labels
#' Named character vector of displayed proxy names; its names select and
#' order the proxies (first on top).
#' @param proxy_shapes
#' Named numeric vector of point shapes; its names must include every proxy
#' of `proxy_labels`. Defaults to `shapes_human_proxies` from the project
#' configuration, so a proxy has the same shape in every figure.
#' @param group_labels
#' Named character vector of displayed group names; its names select and
#' order the facet rows (first on top). The default, `region_labeller`,
#' draws the five continental groups; the overall rows are drawn only when
#' `"All"` is named.
#' @param min_ridge_records
#' Integer, at least 2. A ridgeline is drawn only for a proxy and group with
#' at least this many record balances.
#' @param balance_limits
#' Numeric vector of length 2, the smallest and largest possible balance.
#' Every record balance must lie within it; ridgelines are drawn only
#' within it.
#' @param label_intervals
#' Logical. If `TRUE`, each estimate with an interval is printed above its
#' interval as `estimate (lower, upper)`, for intervals too narrow to see.
#' Values have two decimal places; a bound that would round to zero has
#' four, so that its sign stays visible.
#' The label starts at the end of the interval nearer the panel edge and
#' runs towards the middle of the panel, so it stays inside the panel. It
#' has a white background, which hides the zero line and the ridgelines
#' behind it.
#' @param x_label
#' Character scalar title of the x axis, which names the measure.
#' @param data_flags
#' Optional data frame with the columns `human_proxy`, `continental_group`,
#' and `flag_text` (character, `""` for none), one row per overall row to
#' mark. Flags are printed right of the interval of the overall row, and
#' overall rows without flags (stable) get a thick black outline. When
#' `NULL` (default), nothing is marked.
#' @return
#' A ggplot object with one facet row per labelled group, empty when the
#' group has no row, and one y position per proxy. Overall points and
#' intervals are coloured by outcome class (human:
#' `palette_predictors[["human"]]`, climate:
#' `palette_predictors[["climate"]]`, mixed (interval includes zero):
#' `common_gray`); group points and intervals take the same colours by the
#' side of zero of their interval, by the rule of
#' `classify_human_climate_outcome()` but as a description only. Points
#' without an interval or class are black. The colour legend keeps all three
#' colours, labelled "Human", "Mixed", and "Climate", and is drawn only when
#' a coloured point is drawn; it is titled "Outcome class" when every point
#' is an overall estimate and "95 % interval" otherwise. Rows without an
#' interval (`interval_status` other than `"estimated"`) are drawn as
#' hollow points with a text label,
#' `"n = <n_units>, too few"` for groups too small to resample and
#' `"not estimated"` otherwise. Each point has the shape of its proxy
#' (`proxy_shapes`), filled with its colour or white when it has no
#' interval; the shapes have no legend, and the colour legend shows
#' interval lines. With `data_flags`, the last two layers are the flag
#' labels and the outlines of the stable rows.
#' @details
#' Rows of proxies or groups not named in the labels are dropped, and rows
#' with a non-finite estimate are not drawn. The overall ridgeline of a proxy
#' pools its record balances from every group. Ridgelines share one
#' bandwidth, the mean of the `stats::bw.nrd0()` bandwidths of the drawn
#' proxy and group combinations, and one height scale across facet rows, so
#' their heights are comparable between groups. Their densities are
#' estimated with reflection at `balance_limits`, so records at a limit keep
#' their mass inside the possible range. A label of a point without an
#' interval sits on the side of the point away from zero, unless less than a
#' quarter of the panel width is left on that side. Facet rows and the room
#' above the top proxy do not depend on the data, so a spatial and a
#' temporal panel with the same labels line up when combined side by side.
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
    spd = "Human presence (SPD)",
    kk10 = "Land use (KK10)",
    hyde_3_5_land_use = "Land use (HYDE)"
  ),
  proxy_shapes = shapes_human_proxies,
  group_labels = region_labeller,
  min_ridge_records = 10L,
  balance_limits = c(-1, 1),
  label_intervals = FALSE,
  x_label = "Human-minus-climate balance, zero-truncated, with 95 % interval",
  data_flags = NULL
) {
  vec_required <-
    c(
      "human_proxy", "aggregation_level", "continental_group", "estimate",
      "lwr_95", "upr_95", "n_units", "interval_status", "outcome_class"
    )

  assertthat::assert_that(
    is.data.frame(data_group_metrics),
    all(vec_required %in% names(data_group_metrics)),
    any(
      dplyr::pull(data_group_metrics, "human_proxy") %in% names(proxy_labels)
    ),
    is.character(proxy_labels),
    !is.null(names(proxy_labels)),
    is.character(group_labels),
    !is.null(names(group_labels)),
    is.numeric(min_ridge_records),
    length(min_ridge_records) == 1L,
    isTRUE(min_ridge_records >= 2),
    is.numeric(balance_limits),
    length(balance_limits) == 2L,
    all(is.finite(balance_limits)),
    isTRUE(balance_limits[1] < balance_limits[2]),
    assertthat::is.flag(label_intervals),
    !is.na(label_intervals),
    is.character(x_label),
    length(x_label) == 1L,
    msg = "Group forest plot inputs are not valid."
  )

  assertthat::assert_that(
    is.numeric(proxy_shapes),
    !is.null(names(proxy_shapes)),
    all(names(proxy_labels) %in% names(proxy_shapes)),
    msg = "'proxy_shapes' must name a shape for every proxy of 'proxy_labels'."
  )

  if (
    !is.null(data_flags)
  ) {
    assertthat::assert_that(
      is.data.frame(data_flags),
      all(
        c("human_proxy", "continental_group", "flag_text") %in%
          names(data_flags)
      ),
      is.character(data_flags[["flag_text"]]),
      !anyNA(data_flags[["flag_text"]]),
      msg = stringr::str_c(
        "'data_flags' needs the columns human_proxy, continental_group, ",
        "and a character flag_text without missing values."
      )
    )
  }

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

    vec_finite_balances <-
      dplyr::pull(data_record_balances, "balance") |>
      purrr::keep(is.finite)

    assertthat::assert_that(
      all(vec_finite_balances >= balance_limits[1]),
      all(vec_finite_balances <= balance_limits[2]),
      msg = "Record balances must lie within 'balance_limits'."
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
      names(proxy_labels) %in% dplyr::pull(data_selected, "human_proxy")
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
      # Points without an interval are hollow: white inside the shape.
      point_fill = dplyr::if_else(
        .data[["interval_status"]] == "estimated",
        vec_class_colours[base::as.character(.data[["point_role"]])] |>
          base::unname(),
        "white"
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
    c("Human", "Mixed", "Climate")

  text_colour_title <-
    if (
      isTRUE(is_overall_only)
    ) {
      "Outcome class"
    } else {
      "95 % interval"
    }

  text_colour_guide <-
    if (
      isTRUE(is_classified)
    ) {
      "legend"
    } else {
      "none"
    }

  data_intervals <-
    data_points |>
    dplyr::filter(
      .data[["interval_status"]] == "estimated",
      is.finite(.data[["lwr_95"]]),
      is.finite(.data[["upr_95"]])
    )

  # The overall ridge of a proxy pools its records from every group.
  data_ridges <-
    if (
      is.null(data_record_balances)
    ) {
      tibble::tibble(
        human_proxy = character(),
        continental_group = character(),
        balance = numeric()
      )
    } else {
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

  # One bandwidth for all ridges keeps their smoothness comparable.
  value_bandwidth <-
    if (
      isTRUE(is_ridged)
    ) {
      data_ridges |>
        dplyr::summarise(
          bandwidth = stats::bw.nrd0(.data[["balance"]]),
          .by = dplyr::all_of(c("human_proxy", "continental_group"))
        ) |>
        dplyr::pull("bandwidth") |>
        mean()
    } else {
      NA_real_
    }

  # Reflecting every record at both limits keeps the density of records at
  #    a limit inside the possible range; the copies triple every ridge alike,
  #    so the heights stay comparable.
  data_ridges_reflected <-
    dplyr::bind_rows(
      data_ridges,
      data_ridges |>
        dplyr::mutate(balance = 2 * balance_limits[1] - .data[["balance"]]),
      data_ridges |>
        dplyr::mutate(balance = 2 * balance_limits[2] - .data[["balance"]])
    )

  # Ridges span the whole possible range, which also fixes the panel width.
  vec_density_range <-
    if (
      isTRUE(is_ridged)
    ) {
      balance_limits
    } else {
      numeric()
    }

  # The zero line is always drawn, so the panel always spans zero.
  vec_panel_range <-
    c(
      0,
      dplyr::pull(data_points, "estimate"),
      dplyr::pull(data_intervals, "lwr_95"),
      dplyr::pull(data_intervals, "upr_95"),
      vec_density_range
    ) |>
    range()

  value_panel_width <-
    max(diff(vec_panel_range), .Machine[["double.eps"]])

  # A label goes on the side of its point away from zero, so it does not
  #    cross the zero line, unless that side leaves too little room.
  data_point_labels <-
    data_points |>
    dplyr::filter(!is.na(.data[["point_label"]])) |>
    dplyr::mutate(
      space_right = (vec_panel_range[2] - .data[["estimate"]]) /
        value_panel_width,
      space_left = (.data[["estimate"]] - vec_panel_range[1]) /
        value_panel_width,
      is_right = dplyr::case_when(
        .data[["estimate"]] > 0 & .data[["space_right"]] < 0.25 ~ FALSE,
        .data[["estimate"]] <= 0 & .data[["space_left"]] < 0.25 ~ TRUE,
        .default = .data[["estimate"]] > 0
      ),
      label_hjust = dplyr::if_else(.data[["is_right"]], -0.2, 1.2)
    )

  # An interval label starts at the end of its interval nearer the panel
  #    edge and runs towards the middle, so it stays inside the panel.
  #    A bound that would round to zero gets four decimal places, so that
  #    a borderline interval does not look as if it touched zero.
  data_interval_labels <-
    data_intervals |>
    dplyr::mutate(
      lwr_text = dplyr::if_else(
        abs(.data[["lwr_95"]]) < 0.005,
        formatC(.data[["lwr_95"]], format = "f", digits = 4),
        formatC(.data[["lwr_95"]], format = "f", digits = 2)
      ),
      upr_text = dplyr::if_else(
        abs(.data[["upr_95"]]) < 0.005,
        formatC(.data[["upr_95"]], format = "f", digits = 4),
        formatC(.data[["upr_95"]], format = "f", digits = 2)
      ),
      interval_label = stringr::str_c(
        formatC(.data[["estimate"]], format = "f", digits = 2),
        " (",
        .data[["lwr_text"]],
        ", ",
        .data[["upr_text"]],
        ")"
      ),
      is_left = .data[["estimate"]] < mean(vec_panel_range),
      label_x = dplyr::if_else(
        .data[["is_left"]],
        .data[["lwr_95"]],
        .data[["upr_95"]]
      ),
      label_hjust = dplyr::if_else(.data[["is_left"]], 0, 1)
    )

  # Flags sit a small, fixed distance right of the upper bound of the
  #    overall row they mark; unflagged overall rows are stable.
  data_marked <-
    if (
      is.null(data_flags)
    ) {
      NULL
    } else {
      data_intervals |>
        dplyr::filter(.data[["aggregation_level"]] == "overall") |>
        dplyr::inner_join(
          data_flags |>
            dplyr::select(
              dplyr::all_of(c("human_proxy", "continental_group", "flag_text"))
            ),
          by = dplyr::join_by("human_proxy", "continental_group")
        ) |>
        dplyr::mutate(
          label_x = .data[["upr_95"]] + 0.03 * value_panel_width
        )
    }

  layer_flags <-
    if (
      is.null(data_marked)
    ) {
      NULL
    } else {
      list(
        ggplot2::geom_text(
          data = dplyr::filter(data_marked, .data[["flag_text"]] != ""),
          mapping = ggplot2::aes(
            x = .data[["label_x"]],
            label = .data[["flag_text"]]
          ),
          hjust = 0,
          size = text_size * 0.22,
          colour = common_gray,
          show.legend = FALSE
        ),
        ggplot2::geom_point(
          data = dplyr::filter(data_marked, .data[["flag_text"]] == ""),
          mapping = ggplot2::aes(
            shape = .data[["human_proxy"]],
            fill = .data[["point_fill"]]
          ),
          size = point_size * 1.8,
          colour = "black",
          stroke = 1.1,
          show.legend = FALSE
        )
      )
    }

  layer_ridges <-
    if (
      isTRUE(is_ridged)
    ) {
      ggridges::geom_density_ridges(
        data = data_ridges_reflected,
        mapping = ggplot2::aes(
          x = .data[["balance"]],
          y = .data[["proxy_label"]],
          group = .data[["proxy_label"]]
        ),
        inherit.aes = FALSE,
        bandwidth = value_bandwidth,
        from = balance_limits[1],
        to = balance_limits[2],
        scale = 0.85,
        # One height scale for all facet rows keeps ridges comparable across
        #    groups and spares ggridges from scaling facet rows without
        #    ridges, which would warn.
        panel_scaling = FALSE,
        rel_min_height = 0.005,
        fill = colorspace::lighten(common_gray, amount = 0.85),
        colour = colorspace::lighten(common_gray, amount = 0.5),
        linewidth = line_size
      )
    } else {
      NULL
    }

  layer_interval_labels <-
    if (
      isTRUE(label_intervals)
    ) {
      # A white background without a border hides the zero line and the
      #    ridgelines behind the numbers.
      ggplot2::geom_label(
        data = data_interval_labels,
        mapping = ggplot2::aes(
          x = .data[["label_x"]],
          label = .data[["interval_label"]],
          hjust = .data[["label_hjust"]]
        ),
        nudge_y = 0.32,
        size = text_size * 0.22,
        colour = common_gray,
        fill = "white",
        border.colour = NA,
        label.padding = grid::unit(0.1, "lines"),
        show.legend = FALSE
      )
    } else {
      NULL
    }

  res <-
    data_plot |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = .data[["estimate"]],
        y = .data[["proxy_label"]]
      )
    ) +
    # Group labels sit on the left and proxy labels on the right, as in
    #    every human-proxy figure.
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data[["group_label"]]),
      switch = "y",
      drop = FALSE
    ) +
    # The room for ridges above the top proxy is kept without ridges too, so
    #    the rows of a spatial and a temporal panel line up side by side.
    # Proxy labels on the right leave the left to the group labels.
    ggplot2::scale_y_discrete(
      limits = rev(vec_proxy_levels),
      expand = ggplot2::expansion(add = c(0.5, 1.1)),
      position = "right"
    ) +
    ggplot2::scale_colour_manual(
      values = vec_class_colours,
      breaks = vec_colour_breaks,
      labels = vec_colour_labels,
      drop = FALSE,
      guide = text_colour_guide
    ) +
    # Each proxy has its own shape; the y axis names the proxies.
    ggplot2::scale_shape_manual(
      values = proxy_shapes,
      guide = "none"
    ) +
    ggplot2::scale_fill_identity() +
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
    layer_ridges +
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
      # The colour legend shows intervals, not points, so its keys do not
      #    look like the shape of any proxy.
      show.legend = TRUE
    ) +
    ggplot2::geom_point(
      data = data_points,
      mapping = ggplot2::aes(
        colour = .data[["point_role"]],
        shape = .data[["human_proxy"]],
        fill = .data[["point_fill"]]
      ),
      size = point_size * 1.8,
      stroke = 0.6,
      show.legend = FALSE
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
    ) +
    layer_interval_labels +
    layer_flags

  return(res)
}
