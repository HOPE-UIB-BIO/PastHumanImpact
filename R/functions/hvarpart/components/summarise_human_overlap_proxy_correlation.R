#' @title Summarise the within-unit correlation of the two overlap proxies
#' @description
#' Summarise how closely the demography and land-use proxies follow each
#' other within the fitted units of every overlap run, per continental
#' group and overall.
#' @param list_overlap_results
#' Named list of the public tables of each overlap run;
#' `table_h1_overlap_correlation` is used, with `profile_id`,
#' `correlation`, and either `dataset_id` (records) or `region` (the
#' continental group of continental-group-by-age units).
#' @param data_meta
#' Record metadata with columns `dataset_id` and `region` (the continental
#' group), one row per record.
#' @return
#' A tibble with `profile_id`, `region`, `n_units`, `n_defined` (finite
#' correlations), and the `median`, `lwr_50`, and `upr_50` (quartiles) of
#' the defined correlations; `region = "all"` rows pool the continental
#' groups.
#' @details
#' Records take the continental group of their metadata. The median and
#' quartiles are `NA` when no correlation of a group is defined.
#' @examples
#' \dontrun{
#' summarise_human_overlap_proxy_correlation(
#'   list_overlap_results = overlap_results,
#'   data_meta = meta
#' )
#' }
summarise_human_overlap_proxy_correlation <- function(
  list_overlap_results,
  data_meta
) {
  assertthat::assert_that(
    is.list(list_overlap_results),
    all(purrr::map_lgl(
      .x = list_overlap_results,
      .f = ~ "table_h1_overlap_correlation" %in% names(.x)
    )),
    is.data.frame(data_meta),
    all(c("dataset_id", "region") %in% names(data_meta)),
    !anyDuplicated(data_meta[["dataset_id"]]),
    msg = "Overlap correlation-summary inputs do not satisfy the contract."
  )

  data_correlation <-
    list_overlap_results |>
    purrr::map("table_h1_overlap_correlation") |>
    purrr::map(
      .f = ~ dplyr::select(
        .x,
        dplyr::any_of(c(
          "profile_id", "dataset_id", "region", "correlation"
        ))
      )
    ) |>
    dplyr::bind_rows() |>
    dplyr::left_join(
      data_meta |>
        dplyr::select(dplyr::all_of(c("dataset_id", "region"))) |>
        dplyr::rename(region_record = "region"),
      by = dplyr::join_by("dataset_id"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      region = dplyr::coalesce(
        .data[["region"]],
        .data[["region_record"]]
      )
    )

  res <-
    dplyr::bind_rows(
      data_correlation,
      data_correlation |>
        dplyr::mutate(region = "all")
    ) |>
    dplyr::summarise(
      n_units = dplyr::n(),
      n_defined = sum(is.finite(.data[["correlation"]])),
      median = stats::median(.data[["correlation"]], na.rm = TRUE),
      lwr_50 = stats::quantile(
        .data[["correlation"]],
        probs = 0.25,
        na.rm = TRUE,
        names = FALSE
      ),
      upr_50 = stats::quantile(
        .data[["correlation"]],
        probs = 0.75,
        na.rm = TRUE,
        names = FALSE
      ),
      .by = dplyr::all_of(c("profile_id", "region"))
    )

  return(res)
}
