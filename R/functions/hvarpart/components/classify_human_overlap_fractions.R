#' @title Classify commonality fractions of demography and land-use models
#' @description
#' Reduce the commonality fractions of models with separate demography,
#' land-use, climate, and structural groups to the reported overlap
#' categories, one row per fitted model.
#' @param data_commonality
#' Output of `summarise_hvarpart_commonality_fractions()`.
#' @param id_columns
#' Character vector of columns identifying one fitted model.
#' @param structure_group
#' Name of the structural control group (`"time"` or `"space"`).
#' @param demography_group
#' Name of the demography group.
#' @param land_use_group
#' Name of the land-use group.
#' @param climate_group
#' Name of the climate group.
#' @return
#' A tibble with the `id_columns`, `has_structure` (whether any fraction
#' contains the structural group), `n_fractions`, the additive categories
#' `demography_unique`, `land_use_unique`, `demography_land_use`,
#' `demography_climate`, `land_use_climate`,
#' `demography_land_use_climate`, `human_structure`, `climate_unique`,
#' `climate_structure`, and `structure_unique`, then `total_fraction`,
#' `demography_marginal`, `land_use_marginal`, `human_joint`,
#' `human_common`, and `overlap_share`.
#' @details
#' Each fraction belongs to one additive category, so the ten categories sum
#' to the sum of the fractions (and, within rounding, to
#' `total_fraction`):
#' - fractions without the structural group are named by their groups
#'   (`demography_land_use` is common to exactly demography and land use);
#' - `human_structure` sums every fraction containing the structural group
#'   and at least one human group;
#' - `climate_structure` is common to exactly climate and the structure.
#'
#' `demography_marginal` and `land_use_marginal` sum all fractions containing
#' that group (the adjusted R-squared of the group alone). `human_joint` sums
#' the fractions containing either human group and `human_common` those
#' containing both. `overlap_share` is `human_common / human_joint`, and `NA`
#' when `human_joint` is not positive. Fractions keep their signs; negative
#' values indicate suppression. A category absent from a model is zero. The
#' function stops with an error when a fraction names an unknown group.
#' @examples
#' \dontrun{
#' classify_human_overlap_fractions(
#'   data_commonality = commonality,
#'   id_columns = "dataset_id",
#'   structure_group = "time"
#' )
#' }
classify_human_overlap_fractions <- function(
  data_commonality,
  id_columns,
  structure_group,
  demography_group = "demography",
  land_use_group = "land_use",
  climate_group = "climate"
) {
  assertthat::assert_that(
    is.data.frame(data_commonality),
    is.character(id_columns),
    length(id_columns) > 0L,
    all(c(id_columns, "groups", "fraction", "total_fraction") %in%
      names(data_commonality)),
    assertthat::is.string(structure_group),
    assertthat::is.string(demography_group),
    assertthat::is.string(land_use_group),
    assertthat::is.string(climate_group),
    !anyDuplicated(
      c(structure_group, demography_group, land_use_group, climate_group)
    ),
    msg = "Overlap classification inputs do not satisfy the contract."
  )

  vec_known <-
    c(demography_group, land_use_group, climate_group, structure_group)

  vec_categories <-
    c(
      "demography_unique", "land_use_unique", "demography_land_use",
      "demography_climate", "land_use_climate",
      "demography_land_use_climate", "human_structure", "climate_unique",
      "climate_structure", "structure_unique"
    )

  list_groups <-
    stringr::str_split(data_commonality[["groups"]], "&")

  vec_unknown <-
    list_groups |>
    unlist(use.names = FALSE) |>
    setdiff(vec_known)

  if (
    length(vec_unknown) > 0L
  ) {
    cli::cli_abort(
      c(
        "Commonality fractions name unknown predictor groups.",
        "x" = "Groups: {.val {vec_unknown}}."
      )
    )
  }

  data_membership <-
    data_commonality |>
    dplyr::select(
      dplyr::all_of(c(id_columns, "fraction", "total_fraction"))
    ) |>
    dplyr::mutate(
      has_demography = purrr::map_lgl(list_groups, ~ demography_group %in% .x),
      has_land_use = purrr::map_lgl(list_groups, ~ land_use_group %in% .x),
      has_climate = purrr::map_lgl(list_groups, ~ climate_group %in% .x),
      has_structure = purrr::map_lgl(list_groups, ~ structure_group %in% .x),
      has_human = .data[["has_demography"]] | .data[["has_land_use"]],
      category = dplyr::case_when(
        .data[["has_structure"]] & .data[["has_human"]] ~ "human_structure",
        .data[["has_structure"]] & .data[["has_climate"]] ~
          "climate_structure",
        .data[["has_structure"]] ~ "structure_unique",
        .data[["has_demography"]] & .data[["has_land_use"]] &
          .data[["has_climate"]] ~ "demography_land_use_climate",
        .data[["has_demography"]] & .data[["has_land_use"]] ~
          "demography_land_use",
        .data[["has_demography"]] & .data[["has_climate"]] ~
          "demography_climate",
        .data[["has_land_use"]] & .data[["has_climate"]] ~
          "land_use_climate",
        .data[["has_demography"]] ~ "demography_unique",
        .data[["has_land_use"]] ~ "land_use_unique",
        .default = "climate_unique"
      )
    )

  data_summary <-
    data_membership |>
    dplyr::summarise(
      has_structure = any(.data[["has_structure"]]),
      n_fractions = dplyr::n(),
      total_fraction = dplyr::first(.data[["total_fraction"]]),
      demography_marginal =
        sum(.data[["fraction"]][.data[["has_demography"]]]),
      land_use_marginal = sum(.data[["fraction"]][.data[["has_land_use"]]]),
      human_joint = sum(.data[["fraction"]][.data[["has_human"]]]),
      human_common = sum(
        .data[["fraction"]][
          .data[["has_demography"]] & .data[["has_land_use"]]
        ]
      ),
      .by = dplyr::all_of(id_columns)
    )

  data_categories <-
    data_membership |>
    dplyr::summarise(
      value = sum(.data[["fraction"]]),
      .by = dplyr::all_of(c(id_columns, "category"))
    ) |>
    tidyr::pivot_wider(
      names_from = "category",
      values_from = "value",
      values_fill = 0
    )

  vec_missing_categories <-
    setdiff(vec_categories, names(data_categories))

  data_categories_complete <-
    data_categories |>
    dplyr::mutate(
      !!!rlang::set_names(
        as.list(rep(0, length(vec_missing_categories))),
        vec_missing_categories
      )
    )

  res <-
    data_summary |>
    dplyr::left_join(
      data_categories_complete,
      by = dplyr::join_by(!!!rlang::syms(id_columns)),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      overlap_share = dplyr::if_else(
        .data[["human_joint"]] > 0,
        .data[["human_common"]] / .data[["human_joint"]],
        NA_real_
      )
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        id_columns, "has_structure", "n_fractions", vec_categories,
        "total_fraction", "demography_marginal", "land_use_marginal",
        "human_joint", "human_common", "overlap_share"
      ))
    )

  return(res)
}
