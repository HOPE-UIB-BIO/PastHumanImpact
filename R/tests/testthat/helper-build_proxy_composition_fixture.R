#' @title Build a composition fixture for the multi-proxy temporal plot
#' @description
#' Long zero-truncated human, climate, and space shares for three proxies
#' (`spd`, `kk10`, `events`) in Europe and Asia, plus `hyde_3_5_population`
#' in Oceania only. SPD covers 2,000-3,000 BP, KK10 1,000-3,000 BP, and
#' events 500-3,000 BP, in 500-year steps. Every unit has the shares human
#' 0.5, climate 0.3, and space 0.2, and one extra `time` row of 0.4 that is
#' not part of the composition. KK10 in Asia at 3,000 BP is not estimable:
#' its three shares are `NA`.
#' @return
#' A tibble with columns `human_proxy`, `region`, `age`, `predictor`, and
#' `allocation`.
#' @examples
#' \dontrun{
#' build_proxy_composition_fixture()
#' }
build_proxy_composition_fixture <- function() {
  data_units <-
    dplyr::bind_rows(
      tidyr::expand_grid(
        human_proxy = "spd",
        region = c("Europe", "Asia"),
        age = base::seq(
          from = 2000,
          to = 3000,
          by = 500
        )
      ),
      tidyr::expand_grid(
        human_proxy = "kk10",
        region = c("Europe", "Asia"),
        age = base::seq(
          from = 1000,
          to = 3000,
          by = 500
        )
      ),
      tidyr::expand_grid(
        human_proxy = "events",
        region = c("Europe", "Asia"),
        age = base::seq(
          from = 500,
          to = 3000,
          by = 500
        )
      ),
      tidyr::expand_grid(
        human_proxy = "hyde_3_5_population",
        region = "Oceania",
        age = base::seq(
          from = 2000,
          to = 3000,
          by = 500
        )
      )
    )

  data_shares <-
    tibble::tibble(
      predictor = c("human", "climate", "space", "time"),
      allocation = c(0.5, 0.3, 0.2, 0.4)
    )

  res <-
    data_units |>
    tidyr::crossing(data_shares) |>
    dplyr::mutate(
      allocation = dplyr::if_else(
        .data[["human_proxy"]] == "kk10" &
          .data[["region"]] == "Asia" &
          .data[["age"]] == 3000 &
          .data[["predictor"]] != "time",
        NA_real_,
        .data[["allocation"]]
      )
    )

  return(res)
}
