#' @title Plot temporal H1 compositions side by side for several proxies
#' @description
#' Draw the zero-truncated human, climate, and space composition of every
#' continental-group-by-age unit, with one panel row per continental group
#' and, within it, one band of stacked bars per human proxy, so the
#' single-proxy temporal H1 runs can be compared at the same group and age.
#' @param data_stack
#' Long data frame with columns `human_proxy`, `region` (continental group,
#' data values as in `region_labeller`), `age` (years BP), `predictor`
#' (`human`, `climate`, or `space`), and `allocation` (the zero-truncated
#' share of the predictor). Rows with another predictor or a non-finite
#' allocation are left out. The remaining allocations of each proxy,
#' continental group, and age must sum to one.
#' @param proxy_labels
#' Named character vector of displayed proxy names; its names are the
#' `human_proxy` values to show and its order is the top-to-bottom band
#' order within each continental group. Rows of other proxies are left
#' out, and every named proxy must be
#' present in `data_stack`.
#' @param supplementary_proxies
#' Character vector of proxies (names of `proxy_labels`) to flag as
#' supplementary; their band label gets a second line
#' `"(supplementary)"` and their bars are drawn with `supplementary_alpha`.
#' @param supplementary_alpha
#' Numeric scalar between 0 and 1; the opacity of the bars of
#' `supplementary_proxies`, so they recede behind the main proxies. Bars of
#' other proxies are opaque.
#' @param event_proxies
#' Character vector of proxies whose human contribution is drawn in
#' `event_human_colour` instead of the human colour, because they are expert
#' event series. Names absent from `proxy_labels` are ignored.
#' @param continental_group_labels
#' Named character vector of displayed continental-group names (row labels);
#' its names are the `region` values and its order is the top-to-bottom row
#' order. Defaults to `region_labeller` from the project configuration.
#' @param space_colour
#' Colour of the spatial (dbMEM) control segment.
#' @param event_human_colour
#' Colour of the human segment of event proxies.
#' @return
#' A ggplot object. Its data hold one row per proxy, continental group, age,
#' and predictor, with the factors `proxy_label` (band), `region` (row),
#' `predictor` (`space`, `climate`, `human`), and `fill_group` (`space`,
#' `climate`, `human`, `human_events`), the bar edges `ymin` and `ymax`
#' on the band scale, and the bar opacity `alpha`.
#' @details
#' Age runs from old (left) to young (right) in cal ka BP, on one axis
#' shared by all proxies, so proxies with longer series reach further left.
#' Bars are 360 years wide on the 500-year steps of the time-slice runs.
#' Each band is one unit high, so a full bar is 100 % of the positive
#' contribution; bands are separated by a gap of `0.2`. Continental groups
#' without data are dropped; a missing bar means the unit was not estimable
#' for that proxy. The human segment is at the bottom of each bar and space
#' at the top. The continental-group labels are on the left and the proxy
#' labels on the right, as in the other human-proxy figures.
#' @examples
#' \dontrun{
#' plot_h1_temporal_composition_by_proxy(
#'   data_stack = data_stack,
#'   proxy_labels = c(spd = "SPD", kk10 = "KK10 land use")
#' )
#' }
plot_h1_temporal_composition_by_proxy <- function(
  data_stack,
  proxy_labels,
  supplementary_proxies = base::character(0),
  supplementary_alpha = 0.5,
  event_proxies = "events",
  continental_group_labels = region_labeller,
  space_colour = "#A79BB8",
  event_human_colour = "#DC702E"
) {
  vec_required_columns <-
    c("human_proxy", "region", "age", "predictor", "allocation")

  assertthat::assert_that(
    is.data.frame(data_stack),
    all(vec_required_columns %in% names(data_stack)),
    msg = stringr::str_c(
      "'data_stack' must be a data frame with the columns ",
      stringr::str_c(vec_required_columns, collapse = ", "),
      "."
    )
  )

  assertthat::assert_that(
    is.character(proxy_labels),
    length(proxy_labels) > 0L,
    !is.null(names(proxy_labels)),
    all(nzchar(names(proxy_labels))),
    !anyDuplicated(names(proxy_labels)),
    msg = "'proxy_labels' must be a character vector with unique names."
  )

  vec_absent_proxies <-
    base::setdiff(names(proxy_labels), data_stack[["human_proxy"]])

  assertthat::assert_that(
    length(vec_absent_proxies) == 0L,
    msg = stringr::str_c(
      "Proxies of 'proxy_labels' are absent from 'data_stack': ",
      stringr::str_c(vec_absent_proxies, collapse = ", "),
      "."
    )
  )

  assertthat::assert_that(
    is.character(supplementary_proxies),
    all(supplementary_proxies %in% names(proxy_labels)),
    msg = "'supplementary_proxies' must be names of 'proxy_labels'."
  )

  assertthat::assert_that(
    is.numeric(supplementary_alpha),
    length(supplementary_alpha) == 1L,
    isTRUE(supplementary_alpha >= 0 && supplementary_alpha <= 1),
    msg = "'supplementary_alpha' must be one number between 0 and 1."
  )

  assertthat::assert_that(
    is.character(event_proxies),
    msg = "'event_proxies' must be a character vector."
  )

  assertthat::assert_that(
    is.character(continental_group_labels),
    !is.null(names(continental_group_labels)),
    msg = "'continental_group_labels' must be a named character vector."
  )

  assertthat::assert_that(
    assertthat::is.string(space_colour),
    assertthat::is.string(event_human_colour),
    msg = "'space_colour' and 'event_human_colour' must each be one colour."
  )

  vec_column_labels <-
    dplyr::if_else(
      names(proxy_labels) %in% supplementary_proxies,
      stringr::str_c(proxy_labels, "\n(supplementary)"),
      base::unname(proxy_labels)
    ) |>
    rlang::set_names(names(proxy_labels))

  # The first proxy gets the top band; each band is one unit high.
  band_gap <- 0.2

  vec_band_offset <-
    rlang::set_names(
      (length(proxy_labels) - base::seq_along(proxy_labels)) *
        (1 + band_gap),
      names(proxy_labels)
    )

  vec_fill_levels <-
    c("space", "climate", "human", "human_events")

  data_plot <-
    data_stack |>
    dplyr::filter(
      .data[["human_proxy"]] %in% names(proxy_labels),
      .data[["predictor"]] %in% c("human", "climate", "space"),
      is.finite(.data[["allocation"]])
    ) |>
    dplyr::mutate(
      proxy_label = factor(
        base::unname(vec_column_labels[.data[["human_proxy"]]]),
        levels = base::unname(vec_column_labels)
      ),
      region = factor(
        .data[["region"]],
        levels = names(continental_group_labels)
      ),
      fill_group = factor(
        dplyr::case_when(
          .data[["predictor"]] == "human" &
            .data[["human_proxy"]] %in% event_proxies ~ "human_events",
          .default = .data[["predictor"]]
        ),
        levels = vec_fill_levels
      ),
      predictor = factor(
        .data[["predictor"]],
        levels = c("space", "climate", "human")
      ),
      band_offset = base::unname(vec_band_offset[.data[["human_proxy"]]]),
      alpha = dplyr::if_else(
        .data[["human_proxy"]] %in% supplementary_proxies,
        supplementary_alpha,
        1
      )
    ) |>
    # Human is stacked first, at the bottom of the band, and space last.
    dplyr::arrange(
      .data[["human_proxy"]],
      .data[["region"]],
      .data[["age"]],
      dplyr::desc(.data[["predictor"]])
    ) |>
    dplyr::mutate(
      ymax = .data[["band_offset"]] + base::cumsum(.data[["allocation"]]),
      ymin = .data[["ymax"]] - .data[["allocation"]],
      .by = dplyr::all_of(c("human_proxy", "region", "age"))
    )

  vec_unlabelled_groups <-
    data_stack |>
    dplyr::filter(
      .data[["human_proxy"]] %in% names(proxy_labels),
      !.data[["region"]] %in% names(continental_group_labels)
    ) |>
    dplyr::pull("region") |>
    unique()

  if (
    length(vec_unlabelled_groups) > 0L
  ) {
    cli::cli_abort(
      c(
        "Every continental group must be in 'continental_group_labels'.",
        "i" = "Unlabelled groups: {vec_unlabelled_groups}."
      )
    )
  }

  data_stack_sums <-
    data_plot |>
    dplyr::summarise(
      allocation_sum = sum(.data[["allocation"]]),
      .by = c("human_proxy", "region", "age")
    )

  n_stacks_off <-
    data_stack_sums |>
    dplyr::filter(abs(.data[["allocation_sum"]] - 1) > 1e-10) |>
    nrow()

  if (
    n_stacks_off > 0L
  ) {
    cli::cli_abort(
      c(
        "The shares of each proxy, group, and age must sum to one.",
        "i" = "{n_stacks_off} stack{?s} do{?es/} not."
      )
    )
  }

  vec_fill_values <-
    c(
      space = space_colour,
      climate = palette_predictors[["climate"]],
      human = palette_predictors[["human"]],
      human_events = event_human_colour
    )

  vec_fill_labels <-
    c(
      human = "Human (proxy named on the right)",
      human_events = "Human (expert events)",
      climate = "Climate",
      space = "Space (spatial control)"
    )

  vec_band_breaks <-
    base::rev(vec_band_offset + 0.5)

  res <-
    ggplot2::ggplot(
      data = data_plot,
      mapping = ggplot2::aes(
        xmin = .data[["age"]] - 180,
        xmax = .data[["age"]] + 180,
        ymin = .data[["ymin"]],
        ymax = .data[["ymax"]],
        fill = .data[["fill_group"]],
        alpha = .data[["alpha"]]
      )
    ) +
    # Group labels sit on the left and proxy labels on the right, as in
    #    every human-proxy figure.
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data[["region"]]),
      switch = "y",
      labeller = ggplot2::labeller(
        region = ggplot2::as_labeller(continental_group_labels)
      )
    ) +
    ggplot2::scale_x_reverse(
      breaks = base::seq(
        from = 0,
        to = 20000,
        by = 2000
      ),
      labels = ~ scales::number(.x / 1000, accuracy = 1),
      expand = ggplot2::expansion(add = 150)
    ) +
    ggplot2::scale_y_continuous(
      breaks = base::unname(vec_band_breaks),
      labels = base::unname(vec_column_labels[names(vec_band_breaks)]),
      expand = ggplot2::expansion(add = band_gap / 2),
      # Proxy labels on the right leave the left to the group labels.
      position = "right"
    ) +
    ggplot2::scale_alpha_identity() +
    ggplot2::scale_fill_manual(
      values = vec_fill_values,
      breaks = c("human", "human_events", "climate", "space"),
      labels = vec_fill_labels
    ) +
    ggplot2::labs(
      x = "Age (cal ka BP)",
      y = NULL,
      fill = NULL
    ) +
    ggplot2::theme_classic(base_size = text_size) +
    ggplot2::theme(
      legend.position = "bottom",
      plot.title = ggplot2::element_text(size = text_size),
      plot.title.position = "plot",
      strip.placement = "outside",
      strip.background = ggplot2::element_blank(),
      strip.text.y.left = ggplot2::element_text(
        size = text_size * 0.85,
        angle = 0,
        hjust = 1,
        face = "bold"
      ),
      axis.line.x.bottom = ggplot2::element_line(
        colour = common_gray,
        linewidth = line_size
      ),
      axis.line.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(
        size = text_size * 0.7,
        colour = common_gray
      ),
      axis.text.y = ggplot2::element_text(
        size = text_size * 0.75,
        lineheight = 0.85
      ),
      panel.spacing.y = grid::unit(
        x = 3,
        units = "mm"
      )
    ) +
    # Two legend rows keep the four keys within a two-column figure.
    ggplot2::guides(
      fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE)
    ) +
    ggplot2::geom_rect(
      colour = NA
    )

  return(res)
}
