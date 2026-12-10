#' @title Summarise overlap fractions per continental group and overall
#' @description
#' Apply `summarise_human_overlap_fractions()` within each continental group
#' and once over all continental groups pooled, with the bootstrap kept
#' within continental groups in the pooled summary.
#' @param data_categories
#' Overlap categories with the `group_columns`, the continental-group
#' column, the `strata_columns`, and the `order_column`.
#' @param strata_columns
#' Character vector of bootstrap strata within a continental group, or
#' `NULL`. The continental-group column may be one of them.
#' @param order_column
#' Column ordering units for a moving-block bootstrap, or `NULL`.
#' @param block_length
#' Block length of the moving-block bootstrap.
#' @param n_bootstrap
#' Number of bootstrap replicates.
#' @param seed
#' Integer random seed.
#' @param group_columns
#' Character vector of the grouping columns other than the continental
#' group.
#' @param continental_group_column
#' Name of the continental-group column; in the H1 tables this is the
#' legacy column `region`.
#' @param overall_label
#' Value of the continental-group column in the pooled rows.
#' @return
#' The rows of `summarise_human_overlap_fractions()` per continental group,
#' followed by the pooled rows, whose continental-group column holds
#' `overall_label`.
#' @details
#' The pooled summary resamples within a temporary `stratum` column holding
#' the continental group, crossed with the `strata_columns` other than the
#' continental-group column, so every replicate keeps the number of units
#' in each continental group.
#' @examples
#' \dontrun{
#' summarise_human_overlap_continental_groups(
#'   data_categories = record_categories,
#'   strata_columns = "climatezone"
#' )
#' }
summarise_human_overlap_continental_groups <- function(
  data_categories,
  strata_columns = NULL,
  order_column = NULL,
  block_length = 1L,
  n_bootstrap = 1999L,
  seed = 1234L,
  group_columns = c("profile_id", "record_set"),
  continental_group_column = "region",
  overall_label = "all"
) {
  assertthat::assert_that(
    is.data.frame(data_categories),
    is.character(group_columns),
    assertthat::is.string(continental_group_column),
    assertthat::is.string(overall_label),
    all(c(group_columns, continental_group_column) %in%
      names(data_categories)),
    !"stratum" %in% names(data_categories),
    msg = "Overlap continental-group summary inputs fail the contract."
  )

  vec_summary_groups <-
    c(group_columns, continental_group_column)

  data_by_group <-
    summarise_human_overlap_fractions(
      data_categories = data_categories,
      group_columns = vec_summary_groups,
      strata_columns = strata_columns,
      order_column = order_column,
      block_length = block_length,
      n_bootstrap = n_bootstrap,
      seed = seed
    )

  data_pooled <-
    summarise_human_overlap_fractions(
      data_categories = data_categories |>
        dplyr::mutate(
          stratum = .data[[continental_group_column]],
          "{continental_group_column}" := overall_label
        ),
      group_columns = vec_summary_groups,
      strata_columns = c(
        "stratum",
        setdiff(strata_columns, continental_group_column)
      ),
      order_column = order_column,
      block_length = block_length,
      n_bootstrap = n_bootstrap,
      seed = seed
    )

  res <-
    dplyr::bind_rows(data_by_group, data_pooled)

  return(res)
}
