#' @title Summarise the temporal H1 decision metric leaving out each region
#' @description
#' Recompute the pooled human-minus-climate allocation of one single-proxy
#' temporal H1 run with its block-bootstrap interval after omitting the
#' region-by-age units of one continental region at a time.
#' @param data_composition
#' Estimable unit compositions of the run in long form, with columns
#' `region`, `age`, `predictor`, and `individual`.
#' @param block_length
#' Number of consecutive ages per bootstrap block within a region.
#' @param n_bootstrap
#' Number of bootstrap replicates.
#' @param seed
#' Integer random seed.
#' @return
#' A tibble with one row per omitted region and profile: `omitted_group`
#' followed by the metric columns of
#' `summarise_human_proxy_temporal_decision_metric()`.
#' @details
#' The unit models are not refitted: omitting a region removes its units,
#' which were fitted independently of the other regions.
#' @examples
#' \dontrun{
#' summarise_human_proxy_temporal_leave_region_out(compositions)
#' }
summarise_human_proxy_temporal_leave_region_out <- function(
  data_composition,
  block_length = 3L,
  n_bootstrap = 1999L,
  seed = 1234L
) {
  assertthat::assert_that(
    is.data.frame(data_composition),
    all(c("region", "age", "predictor", "individual") %in%
      names(data_composition)),
    length(unique(data_composition[["region"]])) > 1L,
    msg = "Leave-region-out inputs do not satisfy the contract."
  )

  res <-
    data_composition |>
    dplyr::pull("region") |>
    as.character() |>
    unique() |>
    sort() |>
    purrr::map(
      .f = ~ {
        value_region <- .x

        list_metric <-
          summarise_human_proxy_temporal_decision_metric(
            data_composition = data_composition |>
              dplyr::filter(
                as.character(.data[["region"]]) != value_region
              ),
            block_length = block_length,
            n_bootstrap = n_bootstrap,
            seed = seed
          )

        list_metric[["metric"]] |>
          dplyr::mutate(omitted_group = value_region, .before = 1L)
      }
    ) |>
    dplyr::bind_rows()

  return(res)
}
