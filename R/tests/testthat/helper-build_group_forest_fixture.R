#' @title Build group metrics and record balances for the forest plot
#' @description
#' Rows of a per-continental-group metric table for three proxies (SPD,
#' KK10, HYDE 3.5 population) overall and in two groups, and record
#' balances of SPD and KK10 for those groups. Europe holds 30 records with
#' an interval; Oceania holds 3 records and is too small for one. The
#' overall classes are climate (SPD), no clear dominance (KK10), and human
#' (HYDE 3.5 population).
#' @return
#' A list with `data_group_metrics`, `data_record_balances`, and
#' `group_labels` (overall, Europe, Oceania).
build_group_forest_fixture <- function() {
  data_group_metrics <-
    tibble::tibble(
      human_proxy = base::rep(
        c("spd", "kk10", "hyde_3_5_population"),
        each = 3L
      ),
      aggregation_level = base::rep(
        c("overall", "continental_group", "continental_group"),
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

  set.seed(900723)

  data_record_balances <-
    tidyr::expand_grid(
      human_proxy = c("spd", "kk10"),
      continental_group = c(
        base::rep("Europe", 30L),
        base::rep("Oceania", 3L)
      )
    ) |>
    dplyr::mutate(
      balance = stats::rnorm(n = 66L, mean = -0.2, sd = 0.1)
    )

  res <-
    list(
      data_group_metrics = data_group_metrics,
      data_record_balances = data_record_balances,
      group_labels = c(All = "Overall", Europe = "Europe", Oceania = "Oceania")
    )

  return(res)
}
