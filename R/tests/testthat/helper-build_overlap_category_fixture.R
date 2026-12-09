#' @title Build a fixture of overlap categories for the summary functions
#' @description
#' Five units in two continental groups and two regions, with additive
#' overlap categories and the derived quantities of
#' `classify_human_overlap_fractions()`. One unit has a negative unique
#' demography fraction.
#' @return
#' A tibble with columns `profile_id`, `record_set`, `region`,
#' `climatezone`, the additive categories, `total_fraction`,
#' `demography_marginal`, `land_use_marginal`, `human_joint`,
#' `human_common`, and `overlap_share`.
#' @examples
#' \dontrun{
#' build_overlap_category_fixture()
#' }
build_overlap_category_fixture <- function() {
  data_additive <-
    tibble::tibble(
      profile_id = "ov",
      record_set = "all_estimable",
      region = c("a", "a", "a", "b", "b"),
      climatezone = c("x", "x", "y", "x", "x"),
      demography_unique = c(0.1, 0.2, -0.3, 0.0, 0.4),
      land_use_unique = 0.01,
      demography_land_use = c(0.2, 0.2, 0.2, 0.1, 0.1),
      demography_climate = 0,
      land_use_climate = 0,
      demography_land_use_climate = 0,
      human_structure = 0,
      climate_unique = 0.3,
      climate_structure = 0,
      structure_unique = 0.05
    )

  res <-
    data_additive |>
    dplyr::mutate(
      total_fraction = .data[["demography_unique"]] +
        .data[["land_use_unique"]] + .data[["demography_land_use"]] +
        .data[["climate_unique"]] + .data[["structure_unique"]],
      demography_marginal = .data[["demography_unique"]] +
        .data[["demography_land_use"]],
      land_use_marginal = .data[["land_use_unique"]] +
        .data[["demography_land_use"]],
      human_joint = .data[["demography_unique"]] +
        .data[["land_use_unique"]] + .data[["demography_land_use"]],
      human_common = .data[["demography_land_use"]],
      overlap_share = dplyr::if_else(
        .data[["human_joint"]] > 0,
        .data[["human_common"]] / .data[["human_joint"]],
        NA_real_
      )
    )

  return(res)
}
