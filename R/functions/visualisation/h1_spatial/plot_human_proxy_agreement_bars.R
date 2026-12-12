#' @title Plot the agreement of human proxies per continental group
#' @description
#' Draw one horizontal stacked bar per continental group with the share of
#' records for which 0, 1, ..., n human proxies give a larger zero-truncated
#' human than climate share.
#' @param data_agreement_summary
#' Data frame with one row per group and agreement level and the columns
#' `continental_group` (displayed group name), `n_human_dominant` (whole
#' number from 0 to `n_proxies`), `n_proxies` (one positive whole number for
#' all rows), and `n_records` (non-negative whole number), as written by the
#' agreement-map script.
#' @param group_labels
#' Named character vector whose values are the displayed group names to
#' draw, in order from the top bar down. Groups not in the values, such as
#' an all-groups row, are dropped, and so are labelled groups absent from
#' the data. Default: `region_labeller`.
#' @param min_label_share
#' One number between 0 and 1: the smallest share of a bar whose segment
#' carries its record count. Default: 0.06.
#' @return
#' A ggplot object with one bar per drawn group. Its data hold
#' `group_label` (factor, the first labelled group as the last level so it
#' is drawn on top), `agreement_class` (factor from `"0 of <n>"` to
#' `"<n> of <n>"`), and `share_records`, the share of the records of the
#' group, which sums to one per group with records. The fill colours come
#' from `build_human_proxy_agreement_colours()`. Segments of at least
#' `min_label_share` of a bar carry their record count, and each bar carries
#' its total number of records at its right end.
#' @details
#' Shares are computed from `n_records`, not read from the input. A group
#' without records keeps its row but draws no bar.
#' @examples
#' \dontrun{
#' plot_human_proxy_agreement_bars(
#'   data_agreement_summary = table_agreement_summary
#' )
#' }
plot_human_proxy_agreement_bars <- function(
  data_agreement_summary,
  group_labels = region_labeller,
  min_label_share = 0.06
) {
  vec_required <-
    c("continental_group", "n_human_dominant", "n_proxies", "n_records")

  assertthat::assert_that(
    is.data.frame(data_agreement_summary),
    all(vec_required %in% names(data_agreement_summary)),
    is.character(group_labels),
    length(group_labels) > 0L,
    is.numeric(min_label_share),
    length(min_label_share) == 1L,
    isTRUE(min_label_share >= 0 & min_label_share <= 1),
    any(
      dplyr::pull(data_agreement_summary, "continental_group") %in%
        group_labels
    ),
    msg = "Agreement bar inputs are not valid."
  )

  vec_n_proxies <-
    dplyr::pull(data_agreement_summary, "n_proxies") |>
    base::unique()

  vec_n_records <-
    dplyr::pull(data_agreement_summary, "n_records")

  vec_n_human_dominant <-
    dplyr::pull(data_agreement_summary, "n_human_dominant")

  assertthat::assert_that(
    length(vec_n_proxies) == 1L,
    isTRUE(vec_n_proxies >= 1),
    is.numeric(vec_n_records),
    all(is.finite(vec_n_records)),
    all(vec_n_records >= 0),
    is.numeric(vec_n_human_dominant),
    all(vec_n_human_dominant >= 0),
    all(vec_n_human_dominant <= vec_n_proxies),
    msg = "Agreement bar inputs are not valid."
  )

  vec_class_colours <-
    build_human_proxy_agreement_colours(n_proxies = vec_n_proxies)

  vec_class_levels <-
    names(vec_class_colours)

  # Only labelled groups present in the data get a row.
  vec_group_levels <-
    group_labels[
      group_labels %in%
        dplyr::pull(data_agreement_summary, "continental_group")
    ] |>
    base::unname() |>
    base::rev()

  data_plot <-
    data_agreement_summary |>
    dplyr::filter(.data[["continental_group"]] %in% group_labels) |>
    dplyr::mutate(
      share_records = .data[["n_records"]] /
        base::sum(.data[["n_records"]]),
      n_group_records = base::sum(.data[["n_records"]]),
      .by = "continental_group"
    ) |>
    dplyr::mutate(
      share_records = dplyr::coalesce(.data[["share_records"]], 0),
      group_label = factor(
        .data[["continental_group"]],
        levels = vec_group_levels
      ),
      agreement_class = factor(
        stringr::str_c(
          base::as.integer(.data[["n_human_dominant"]]),
          " of ",
          base::as.integer(vec_n_proxies)
        ),
        levels = vec_class_levels
      )
    ) |>
    dplyr::arrange(
      .data[["group_label"]],
      .data[["agreement_class"]]
    )

  # Bars stack from the climate end at zero to the human end at one, so the
  #    segment centres are the cumulative shares minus half a segment.
  data_segment_labels <-
    data_plot |>
    dplyr::mutate(
      share_end = base::cumsum(.data[["share_records"]]),
      share_centre = .data[["share_end"]] - .data[["share_records"]] / 2,
      .by = "continental_group"
    ) |>
    dplyr::filter(.data[["share_records"]] >= min_label_share) |>
    dplyr::mutate(
      label_colour = dplyr::if_else(
        .data[["agreement_class"]] == vec_class_levels[[1]],
        "white",
        "black"
      )
    )

  data_total_labels <-
    data_plot |>
    dplyr::distinct(
      .data[["group_label"]],
      .data[["n_group_records"]]
    ) |>
    dplyr::mutate(
      total_label = stringr::str_c("n = ", .data[["n_group_records"]])
    )

  res <-
    data_plot |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = .data[["share_records"]],
        y = .data[["group_label"]]
      )
    ) +
    ggplot2::scale_x_continuous(
      labels = scales::label_percent(suffix = "\u00a0%"),
      breaks = base::seq(from = 0, to = 1, by = 0.25),
      expand = ggplot2::expansion(mult = c(0, 0.12))
    ) +
    ggplot2::scale_y_discrete(drop = FALSE) +
    ggplot2::scale_fill_manual(
      values = vec_class_colours,
      limits = vec_class_levels,
      breaks = vec_class_levels,
      drop = FALSE
    ) +
    ggplot2::scale_colour_identity() +
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        nrow = 1L,
        title.position = "top"
      )
    ) +
    ggplot2::labs(
      x = "Share of records",
      y = NULL,
      fill = stringr::str_c(
        "Human proxies with a larger zero-truncated human than climate ",
        "share"
      )
    ) +
    ggplot2::theme_classic(base_size = text_size) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.title = ggplot2::element_text(
        size = text_size * 0.9,
        colour = common_gray
      ),
      legend.text = ggplot2::element_text(
        size = text_size * 0.85,
        colour = common_gray
      ),
      axis.title.x = ggplot2::element_text(size = text_size * 0.9)
    ) +
    ggplot2::geom_col(
      mapping = ggplot2::aes(fill = .data[["agreement_class"]]),
      position = ggplot2::position_stack(reverse = TRUE),
      width = 0.7,
      colour = "white",
      linewidth = line_size
    ) +
    ggplot2::geom_text(
      data = data_segment_labels,
      mapping = ggplot2::aes(
        x = .data[["share_centre"]],
        label = .data[["n_records"]],
        colour = .data[["label_colour"]]
      ),
      size = text_size * 0.25
    ) +
    ggplot2::geom_text(
      data = data_total_labels,
      mapping = ggplot2::aes(
        x = 1.01,
        label = .data[["total_label"]]
      ),
      hjust = 0,
      size = text_size * 0.25,
      colour = common_gray
    )

  return(res)
}
