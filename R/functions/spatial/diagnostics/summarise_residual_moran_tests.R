#' @title Summarise residual Moran's I tests across HVarPart models
#' @description
#' Count, per group, how many residual Moran's I tests of the fitted
#' HVarPart models show positive autocorrelation, and summarise the observed
#' statistics.
#' @param data_moran
#' Residual Moran rows with columns `moran_i` and
#' `positive_autocorrelation` and the columns named in `group_vars`.
#' @param group_vars
#' Grouping columns, for example `profile_id`, `stage`, and `distance_km`.
#' @return
#' A tibble with one row per group: `n_tests`, `n_positive`,
#' `share_positive`, `median_moran_i`, `min_moran_i`, and `max_moran_i`.
#' @details
#' Tests without a finite statistic are dropped. A group with no finite test
#' is dropped.
#' @examples
#' \dontrun{
#' summarise_residual_moran_tests(residual_moran, c("profile_id", "stage"))
#' }
summarise_residual_moran_tests <- function(
  data_moran,
  group_vars
) {
  assertthat::assert_that(
    is.data.frame(data_moran),
    is.character(group_vars),
    all(c(group_vars, "moran_i", "positive_autocorrelation") %in%
      names(data_moran)),
    msg = "Residual Moran inputs do not satisfy the contract."
  )

  res <-
    data_moran |>
    dplyr::filter(is.finite(.data[["moran_i"]])) |>
    dplyr::summarise(
      n_tests = dplyr::n(),
      n_positive = sum(.data[["positive_autocorrelation"]] %in% TRUE),
      median_moran_i = stats::median(.data[["moran_i"]]),
      min_moran_i = min(.data[["moran_i"]]),
      max_moran_i = max(.data[["moran_i"]]),
      .by = dplyr::all_of(group_vars)
    ) |>
    dplyr::mutate(
      share_positive = .data[["n_positive"]] / .data[["n_tests"]],
      .after = "n_positive"
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(group_vars)))

  return(res)
}
