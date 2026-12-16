#' @title Plot an overview of the human-proxy outcome cells
#' @description
#' Show the headline human-minus-climate balance and its 95 % interval of
#' every outcome cell, coloured by outcome class, with the flags of cells
#' whose class is not stable printed beside the interval and the points of
#' stable cells outlined in bold, optionally over
#' ridgelines of the unit balances behind each estimate. Analyses are the
#' outer row labels on the left, proxies the rows within each analysis
#' (labelled on the right), and windows the panel columns, as in the other
#' human-proxy figures.
#' @param data_outcomes
#' Data frame with one row per analysis, proxy, and window, and the columns
#' `analysis`, `human_proxy`, `age_window`, `estimate`, `lwr_95`, `upr_95`
#' (numeric), `outcome_class` (`human`, `climate`, or
#' `no_clear_dominance`), and `flag_text` (character; the flags to print,
#' `""` for none).
#' @param data_unit_balances
#' Optional data frame of unit balances (records, continental-group-by-age
#' units, or H2 groups) with the columns `analysis`, `human_proxy`,
#' `age_window`, and `balance` (numeric, within `balance_limits`), one row
#' per unit of a cell. When `NULL` (default), no ridgelines are drawn.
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
#' @param balance_limits
#' Numeric vector of length 2, the smallest and largest possible balance.
#' Ridgelines are drawn only within it.
#' @param min_ridge_units
#' Integer, at least 2. A ridgeline is drawn only for a cell with at least
#' this many unit balances.
#' @param x_label
#' Character scalar; the title of the x axis.
#' @return
#' A ggplot object. Its data hold the selected rows with the factors
#' `analysis_label`, `proxy_label` (levels reversed, so the first proxy is
#' on top), `window_label`, and `outcome_class`. Layers: the ridgelines
#' (only with `data_unit_balances`), the zero line, the intervals, the
#' points, the flag labels (only for rows with flags), and the bold outlines
#' of the points of stable cells (rows without flags).
#' @details
#' Each point has the shape of its proxy, filled with its class colour.
#' Points and intervals are coloured by outcome class (human:
#' `palette_predictors[["human"]]`, climate:
#' `palette_predictors[["climate"]]`, mixed (interval includes zero):
#' `common_gray`), labelled "Human", "Mixed", and "Climate".
#' All panels share one x axis, so balances can be compared across
#' analyses; with ridgelines it spans `balance_limits`. Ridgelines are
#' unweighted densities of the unit balances of each cell, estimated with
#' one bandwidth for all cells (the mean of their `stats::bw.nrd0()`
#' bandwidths) and with reflection at `balance_limits`, and drawn on one
#' height scale, as in `plot_human_proxy_group_forest()`. Flag labels start
#' just right of the upper interval bound. A cell without flags keeps its
#' class in every variant, so its point gets a thick black outline. The
#' colour legend shows interval
#' lines, so its keys do not look like the
#' shape of any proxy.
#' @examples
#' \dontrun{
#' plot_human_proxy_outcome_overview(data_outcomes = data_outcome_display)
#' }
plot_human_proxy_outcome_overview <- function(
  data_outcomes,
  data_unit_balances = NULL,
  analysis_labels = c(
    spatial_h1 = "Spatial H1",
    temporal_h1 = "Temporal H1",
    h2 = "H2"
  ),
  proxy_labels = c(
    spd = "Human presence (SPD)",
    kk10 = "Land use (KK10)",
    hyde_3_5_land_use = "Land use (HYDE)"
  ),
  proxy_shapes = shapes_human_proxies,
  window_labels = c(
    native = "Native window (main)",
    common_cohort = "Common cohort (check)"
  ),
  balance_limits = c(-1, 1),
  min_ridge_units = 10L,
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

  assertthat::assert_that(
    is.numeric(balance_limits),
    length(balance_limits) == 2L,
    all(is.finite(balance_limits)),
    isTRUE(balance_limits[1] < balance_limits[2]),
    is.numeric(min_ridge_units),
    length(min_ridge_units) == 1L,
    isTRUE(min_ridge_units >= 2),
    msg = stringr::str_c(
      "'balance_limits' must be two increasing finite numbers and ",
      "'min_ridge_units' one number of at least 2."
    )
  )

  if (
    !is.null(data_unit_balances)
  ) {
    assertthat::assert_that(
      is.data.frame(data_unit_balances),
      all(
        c("analysis", "human_proxy", "age_window", "balance") %in%
          names(data_unit_balances)
      ),
      is.numeric(data_unit_balances[["balance"]]),
      msg = stringr::str_c(
        "'data_unit_balances' must be a data frame with the columns ",
        "analysis, human_proxy, age_window, and a numeric balance."
      )
    )

    vec_finite_balances <-
      dplyr::pull(data_unit_balances, "balance") |>
      purrr::keep(is.finite)

    assertthat::assert_that(
      all(vec_finite_balances >= balance_limits[1]),
      all(vec_finite_balances <= balance_limits[2]),
      msg = "'data_unit_balances' must lie within 'balance_limits'."
    )
  }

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

  # Each cell's ridge holds the unit balances behind its estimate.
  data_ridges <-
    if (
      is.null(data_unit_balances)
    ) {
      tibble::tibble(
        analysis_label = factor(),
        proxy_label = factor(),
        window_label = factor(),
        balance = numeric()
      )
    } else {
      data_unit_balances |>
        dplyr::mutate(
          dplyr::across(
            .cols = dplyr::all_of(c("analysis", "human_proxy", "age_window")),
            .fns = base::as.character
          )
        ) |>
        dplyr::filter(
          .data[["analysis"]] %in% names(analysis_labels),
          .data[["human_proxy"]] %in% names(proxy_labels),
          .data[["age_window"]] %in% names(window_labels),
          is.finite(.data[["balance"]])
        ) |>
        dplyr::add_count(
          .data[["analysis"]],
          .data[["human_proxy"]],
          .data[["age_window"]],
          name = "n_units"
        ) |>
        dplyr::filter(.data[["n_units"]] >= min_ridge_units) |>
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
          )
        )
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
          .by = dplyr::all_of(c("analysis", "human_proxy", "age_window"))
        ) |>
        dplyr::pull("bandwidth") |>
        mean()
    } else {
      NA_real_
    }

  # Reflecting every unit at both limits keeps the density of units at a
  #    limit inside the possible range; the copies triple every ridge alike,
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

  # The flags start a small, fixed distance right of the upper bound.
  x_span <-
    base::diff(
      base::range(
        c(data_plot[["lwr_95"]], data_plot[["upr_95"]], 0, vec_density_range)
      )
    )

  # Cells without flags keep their class in every variant: stable.
  data_stable <-
    data_plot |>
    dplyr::filter(.data[["flag_text"]] == "")

  data_flags <-
    data_plot |>
    dplyr::filter(.data[["flag_text"]] != "") |>
    dplyr::mutate(
      label_x = .data[["upr_95"]] + 0.03 * x_span
    )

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
        # One height scale for all panels keeps ridges comparable.
        panel_scaling = FALSE,
        rel_min_height = 0.005,
        fill = colorspace::lighten(common_gray, amount = 0.85),
        colour = colorspace::lighten(common_gray, amount = 0.5),
        linewidth = line_size
      )
    } else {
      NULL
    }

  # Without ridges the axis keeps room right of the intervals for the flags;
  #    with ridges it spans the possible range of a balance.
  vec_x_expand <-
    if (
      isTRUE(is_ridged)
    ) {
      ggplot2::expansion(mult = c(0.02, 0.02))
    } else {
      ggplot2::expansion(mult = c(0.05, 0.2))
    }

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
    ggplot2::scale_x_continuous(
      expand = vec_x_expand
    ) +
    # Proxy labels on the right leave the left to the analysis labels. The
    #    room above the top proxy holds its ridge.
    ggplot2::scale_y_discrete(
      position = "right",
      expand = ggplot2::expansion(add = c(0.5, 0.9))
    ) +
    ggplot2::scale_colour_manual(
      values = vec_class_colours,
      breaks = vec_classes,
      labels = c("Human", "Mixed", "Climate"),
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
      # Wider between windows, so the end labels of the x axes do not touch.
      panel.spacing.x = grid::unit(6, "mm"),
      panel.spacing.y = grid::unit(3, "mm")
    ) +
    layer_ridges +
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
    ggplot2::geom_point(
      data = data_stable,
      mapping = ggplot2::aes(
        shape = .data[["human_proxy"]],
        fill = .data[["outcome_class"]]
      ),
      size = point_size * 2.2,
      colour = "black",
      stroke = 1.2,
      show.legend = FALSE
    )

  return(res)
}
