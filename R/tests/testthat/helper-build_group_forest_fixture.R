build_group_forest_fixture <- function() {
  data_group_metrics <-
    tibble::tibble(
      human_proxy = base::rep(
        c("spd", "kk10", "hyde_3_5_population"),
        each = 3L
      ),
      aggregation_level = base::rep(
        c("overall", "region", "region"),
        times = 3L
      ),
      continental_group = base::rep(
        c("All", "Europe", "Oceania"),
        times = 3L
      ),
      estimate = c(-0.3, -0.2, -0.4, 0.05, 0.1, 0.2, 0.3, 0.2, 0.1),
      lwr_95 = c(-0.35, -0.3, NA, -0.02, 0.0, NA, 0.2, 0.1, NA),
      upr_95 = c(-0.25, -0.1, NA, 0.12, 0.2, NA, 0.4, 0.3, NA),
      n_units = base::rep(c(33L, 30L, 3L), times = 3L),
      interval_status = base::rep(
        c("estimated", "estimated", "too_few_units"),
        times = 3L
      ),
      outcome_class = c(
        "climate", NA, NA,
        "no_clear_dominance", NA, NA,
        "human", NA, NA
      )
    )

  data_record_balances <-
    withr::with_seed(
      seed = 900723,
      code = tidyr::expand_grid(
        human_proxy = c("spd", "kk10"),
        continental_group = c(
          base::rep("Europe", 30L),
          base::rep("Oceania", 3L)
        )
      ) |>
        dplyr::mutate(
          balance = stats::rnorm(n = 66L, mean = -0.2, sd = 0.1)
        )
    )

  res <-
    list(
      data_group_metrics = data_group_metrics,
      data_record_balances = data_record_balances,
      group_labels = c(All = "Overall", Europe = "Europe", Oceania = "Oceania")
    )

  return(res)
}
