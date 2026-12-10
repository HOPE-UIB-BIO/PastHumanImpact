#' @title Build spatial balance records in two continental groups
#' @description
#' Forty records on a line of longitudes (0.1 degree apart at 45 degrees
#' north) in two continental groups: `A` with 24 records (strata `cold` and
#' `warm`, 12 each) and `B` with 16 records (`cold` and `warm`, 8 each).
#' Balances, weights, and contributions are drawn with seed 900723.
#' @return
#' A tibble with the columns required by `fit_spatial_importance()` and
#' `fit_human_proxy_spatial_decision_metric()`: `model_id`, `long`, `lat`,
#' `region`, `climatezone`, `signed_difference`, `signed_weight`,
#' `zero_balance`, `zero_weight`, `human`, `climate`, and `time`.
#' @examples
#' \dontrun{
#' build_spatial_group_records_fixture()
#' }
build_spatial_group_records_fixture <- function() {
  n_records <- 40L

  res <-
    withr::with_seed(
      seed = 900723,
      code = tibble::tibble(
        model_id = stringr::str_c("model_", base::seq_len(n_records)),
        long = base::seq(
          from = 0,
          to = 3.9,
          by = 0.1
        ),
        lat = 45,
        region = base::rep(
          x = c("A", "B"),
          times = c(24L, 16L)
        ),
        climatezone = base::rep(
          x = c("cold", "warm", "cold", "warm"),
          times = c(12L, 12L, 8L, 8L)
        ),
        signed_difference = stats::rnorm(
          n = n_records,
          mean = -0.05,
          sd = 0.1
        ),
        signed_weight = stats::runif(
          n = n_records,
          min = 0.2,
          max = 0.8
        ),
        zero_balance = stats::runif(
          n = n_records,
          min = -1,
          max = 0.6
        ),
        zero_weight = stats::runif(
          n = n_records,
          min = 0.1,
          max = 0.5
        ),
        human = stats::runif(
          n = n_records,
          min = 0,
          max = 0.3
        ),
        climate = stats::runif(
          n = n_records,
          min = 0,
          max = 0.3
        ),
        time = stats::runif(
          n = n_records,
          min = 0,
          max = 0.2
        )
      )
    )

  return(res)
}
