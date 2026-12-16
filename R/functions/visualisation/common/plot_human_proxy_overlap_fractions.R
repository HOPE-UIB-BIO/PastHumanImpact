#' @title Plot the human-presence and land-use overlap fractions
#' @description
#' Show, per continental group and overall, the mean total adjusted R2 of
#' the overlap models split into four additive parts: variation explained by
#' human presence (the demography proxy) but not land use, variation shared
#' by both proxies, variation explained by land use but not human presence,
#' and the remaining explained
#' variation (climate and the structural control without either proxy).
#' Continental groups are panel rows labelled on the left, the overall
#' summary on top and the others in the configured order; within each, the
#' proxy pairings are horizontal bars labelled on the right. Panel columns
#' are the scales, each with its own axis.
#' @param data_summary
#' Long summary of the overlap fractions (from
#' `summarise_human_overlap_fractions()`) with an added `analysis` column
#' (`spatial_h1`, `temporal_h1`) and `pairing` column, and columns
#' `record_set`, `region`, `n_units`, `quantity`, and `mean`. The quantities
#' `demography_marginal`, `land_use_marginal`, `human_common`,
#' `human_joint`, `total_fraction`, and `overlap_share` are used.
#' @param record_set
#' Character scalar; the record set to show (`all_estimable` or
#' `main_shared`).
#' @param pairing_labels
#' Named character vector of displayed pairing names (bars within each
#' continental group, top to bottom); its names select and order the
#' pairings.
#' @param analysis_labels
#' Named character vector of displayed scale names (panel columns).
#' @param continental_group_labels
#' Named character vector of displayed continental-group names; its names
#' are the `region` values of the data and its order is the top-to-bottom
#' order.
#' Defaults to `region_labeller` from the project configuration.
#' @param continental_group_overall
#' Character scalar; the `region` value of the overall summary, drawn on top
#' and labelled "All continental groups".
#' @return
#' A ggplot object. Its data hold one row per scale, pairing, continental
#' group, and part, with the part value in `value`; the four parts of a bar
#' sum to the mean total adjusted R2. Negative parts are drawn left of zero.
#' The label at the end of each bar gives the overlap share (pooled common over
#' joint human fraction) and the number of units.
#' @details
#' Human presence, not land use, is `demography_marginal - human_common`;
#' land use, not human presence, is `land_use_marginal - human_common`;
#' shared is `human_common`; and the remaining explained variation is
#' `total_fraction - human_joint`. Because all four are differences of
#' means, they add up exactly. Every part
#' includes the variation it shares with climate and the structural control.
#' The three human parts are shades of the human colour
#' (`palette_predictors[["human"]]`), darkest for the shared part and
#' lightest for land use only; the remaining part is neutral grey.
#' @examples
#' \dontrun{
#' plot_human_proxy_overlap_fractions(overlap_summary)
#' }
plot_human_proxy_overlap_fractions <- function(
  data_summary,
  record_set = "all_estimable",
  pairing_labels = c(
    spd_kk10 = "SPD + KK10",
    hyde_3_5_population_kk10 = "HYDE 3.5 population + KK10"
  ),
  analysis_labels = c(
    spatial_h1 = "Spatial H1 (among sequences)",
    temporal_h1 = "Temporal H1 (through time)"
  ),
  continental_group_labels = region_labeller,
  continental_group_overall = "all"
) {
  vec_required <-
    c(
      "analysis", "pairing", "record_set", "region", "n_units", "quantity",
      "mean"
    )

  vec_quantities <-
    c(
      "demography_marginal", "land_use_marginal", "human_common",
      "human_joint", "total_fraction", "overlap_share"
    )

  assertthat::assert_that(
    is.data.frame(data_summary),
    all(vec_required %in% names(data_summary)),
    all(vec_quantities %in% data_summary[["quantity"]]),
    assertthat::is.string(record_set),
    record_set %in% data_summary[["record_set"]],
    is.character(pairing_labels),
    !is.null(names(pairing_labels)),
    is.character(analysis_labels),
    !is.null(names(analysis_labels)),
    is.character(continental_group_labels),
    !is.null(names(continental_group_labels)),
    assertthat::is.string(continental_group_overall),
    msg = "The overlap-fraction plot inputs do not satisfy the specification."
  )

  # The human parts are shades of the human colour, darkest for the part
  #   shared by both proxies, so the overlap stands out and the stack stays
  #   readable in greyscale.
  palette_human_overlap <-
    c(
      demography_only = palette_predictors[["human"]],
      shared = colorspace::darken(
        palette_predictors[["human"]],
        amount = 0.4
      ),
      land_use_only = colorspace::lighten(
        palette_predictors[["human"]],
        amount = 0.55
      ),
      other_explained = colorspace::lighten(common_gray, amount = 0.75)
    )

  vec_part_labels <-
    c(
      demography_only = "Human presence, not land use",
      shared = "Shared by human presence and land use",
      land_use_only = "Land use, not human presence",
      other_explained = "Other explained variation"
    )

  # A local copy avoids data masking by the column of the same name.
  record_set_selected <- record_set

  data_wide <-
    data_summary |>
    dplyr::filter(
      .data[["record_set"]] == record_set_selected,
      .data[["pairing"]] %in% names(pairing_labels),
      .data[["analysis"]] %in% names(analysis_labels),
      .data[["quantity"]] %in% vec_quantities
    ) |>
    dplyr::mutate(
      n_units = max(.data[["n_units"]]),
      .by = dplyr::all_of(c("analysis", "pairing", "region"))
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "analysis", "pairing", "record_set", "region", "n_units", "quantity",
        "mean"
      ))
    ) |>
    tidyr::pivot_wider(names_from = "quantity", values_from = "mean")

  vec_groups_present <-
    setdiff(unique(dplyr::pull(data_wide, "region")), continental_group_overall)

  assertthat::assert_that(
    all(vec_groups_present %in% names(continental_group_labels)),
    msg = "The overlap-fraction plot has continental groups without a label."
  )

  # Continental groups follow the configured order, not the alphabet.
  vec_continental_group_labels <-
    c(
      rlang::set_names("All continental groups", continental_group_overall),
      continental_group_labels[
        names(continental_group_labels) %in% vec_groups_present
      ]
    )

  data_parts <-
    data_wide |>
    dplyr::mutate(
      demography_only = .data[["demography_marginal"]] -
        .data[["human_common"]],
      shared = .data[["human_common"]],
      land_use_only = .data[["land_use_marginal"]] -
        .data[["human_common"]],
      other_explained = .data[["total_fraction"]] - .data[["human_joint"]],
      region_label = factor(
        unname(vec_continental_group_labels[.data[["region"]]]),
        levels = unname(vec_continental_group_labels)
      ),
      analysis_label = factor(
        unname(analysis_labels[.data[["analysis"]]]),
        levels = unname(analysis_labels)
      ),
      pairing_label = factor(
        unname(pairing_labels[.data[["pairing"]]]),
        levels = unname(pairing_labels)
      )
    )

  data_plot <-
    data_parts |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(names(vec_part_labels)),
      names_to = "part",
      values_to = "value"
    ) |>
    dplyr::mutate(
      part = factor(.data[["part"]], levels = names(vec_part_labels))
    ) |>
    dplyr::arrange(
      .data[["analysis_label"]],
      .data[["pairing_label"]],
      .data[["region_label"]],
      .data[["part"]]
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "analysis", "pairing", "record_set", "region", "n_units",
        "analysis_label", "pairing_label", "region_label", "part", "value"
      ))
    )

  data_labels <-
    data_plot |>
    dplyr::summarise(
      value_label = sum(pmax(.data[["value"]], 0)),
      .by = dplyr::all_of(c(
        "analysis", "pairing", "region", "n_units", "analysis_label",
        "pairing_label", "region_label"
      ))
    ) |>
    dplyr::left_join(
      data_parts |>
        dplyr::select(
          dplyr::all_of(c("analysis", "pairing", "region", "overlap_share"))
        ),
      by = dplyr::join_by("analysis", "pairing", "region"),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      label = stringr::str_c(
        dplyr::if_else(
          is.finite(.data[["overlap_share"]]),
          # Adding zero turns a rounded negative zero into "0 %".
          sprintf(
            "%.0f %%",
            round(100 * .data[["overlap_share"]]) + 0
          ),
          "NA"
        ),
        " (n = ",
        .data[["n_units"]],
        ")"
      )
    )

  res <-
    data_plot |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = .data[["value"]],
        y = .data[["pairing_label"]],
        fill = .data[["part"]]
      )
    ) +
    # Group labels sit on the left and pairing labels on the right, as in
    #    every human-proxy figure.
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data[["region_label"]]),
      cols = ggplot2::vars(.data[["analysis_label"]]),
      scales = "free_x",
      switch = "y"
    ) +
    ggplot2::scale_x_continuous(
      # Room on the right for the share and unit labels.
      expand = ggplot2::expansion(mult = c(0.03, 0.7))
    ) +
    # Reversed limits draw the first pairing on top; pairing labels on the
    #    right leave the left to the group labels.
    ggplot2::scale_y_discrete(limits = rev, position = "right") +
    ggplot2::scale_fill_manual(
      values = palette_human_overlap,
      breaks = names(vec_part_labels),
      labels = unname(vec_part_labels),
      drop = FALSE
    ) +
    ggplot2::labs(
      x = "Mean adjusted R\u00b2 (signed)",
      y = NULL,
      fill = NULL,
      caption = stringr::str_c(
        "Each part includes variation shared with climate and the ",
        "structural control (time in spatial H1, dbMEMs in temporal H1).\n",
        "Labels: overlap share (shared over all human-explained variation) ",
        "and number of sequences or continental-group-by-age units."
      )
    ) +
    ggplot2::theme_classic(base_size = text_size) +
    ggplot2::theme(
      legend.position = "bottom",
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
      axis.text.y = ggplot2::element_text(size = text_size * 0.75),
      axis.text.x = ggplot2::element_text(size = text_size * 0.7),
      axis.title.x = ggplot2::element_text(size = text_size * 0.8),
      plot.caption = ggplot2::element_text(
        size = text_size * 0.7,
        colour = common_gray
      ),
      panel.spacing = grid::unit(4, "mm")
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE)
    ) +
    ggplot2::geom_col(
      position = ggplot2::position_stack(reverse = TRUE),
      width = 0.7,
      colour = "white",
      linewidth = line_size * 2
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      colour = common_gray,
      linewidth = line_size * 3
    ) +
    ggplot2::geom_text(
      data = data_labels,
      mapping = ggplot2::aes(
        x = .data[["value_label"]],
        y = .data[["pairing_label"]],
        label = .data[["label"]]
      ),
      inherit.aes = FALSE,
      hjust = -0.08,
      size = text_size * 0.22,
      colour = common_gray
    )

  return(res)
}
