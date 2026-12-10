#' @title Build a summary fixture for the overlap-fraction plot
#' @description
#' Long-format means of the overlap quantities for two scales, two pairings,
#' two record sets, and three continental groups. Asia has a negative common
#' fraction.
#' @return
#' A tibble with columns `analysis`, `pairing`, `record_set`, `region`,
#' `n_units`, `quantity`, and `mean`.
#' @examples
#' \dontrun{
#' build_overlap_summary_fixture()
#' }
build_overlap_summary_fixture <- function() {
  data_grid <-
    tidyr::expand_grid(
      analysis = c("spatial_h1", "temporal_h1"),
      pairing = c("spd_kk10", "hyde_3_5_population_kk10"),
      record_set = c("all_estimable", "main_shared"),
      region = c("all", "Europe", "Asia")
    )

  res <-
    data_grid |>
    dplyr::mutate(
      n_units = 10L,
      demography_marginal = 0.10,
      land_use_marginal = 0.25,
      human_common = dplyr::if_else(
        .data[["region"]] == "Asia",
        -0.02,
        0.05
      ),
      total_fraction = 0.45
    ) |>
    dplyr::mutate(
      human_joint = .data[["demography_marginal"]] +
        .data[["land_use_marginal"]] - .data[["human_common"]],
      overlap_share = .data[["human_common"]] / .data[["human_joint"]]
    ) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(c(
        "demography_marginal", "land_use_marginal", "human_common",
        "human_joint", "total_fraction", "overlap_share"
      )),
      names_to = "quantity",
      values_to = "mean"
    )

  return(res)
}
