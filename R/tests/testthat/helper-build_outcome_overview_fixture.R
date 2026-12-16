build_outcome_overview_fixture <- function() {
  res <-
    tidyr::expand_grid(
      analysis = c("spatial_h1", "temporal_h1", "h2"),
      human_proxy = c("spd", "kk10", "hyde_3_5_land_use"),
      age_window = c("common_cohort", "native")
    ) |>
    dplyr::mutate(
      estimate = base::seq(from = -0.5, to = 0.35, length.out = 18L),
      lwr_95 = .data[["estimate"]] - 0.1,
      upr_95 = .data[["estimate"]] + 0.1,
      outcome_class = dplyr::case_when(
        .data[["lwr_95"]] > 0 ~ "human",
        .data[["upr_95"]] < 0 ~ "climate",
        .default = "no_clear_dominance"
      ),
      flag_text = dplyr::if_else(
        .data[["human_proxy"]] == "kk10" &
          .data[["age_window"]] == "native",
        "P, R",
        ""
      )
    )

  return(res)
}
