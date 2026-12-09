#' @title Summarise demography and land-use overlap fractions across units
#' @description
#' Summarise the overlap categories of many fitted units (records or
#' continental-group-by-age units) per group, with descriptive percentile
#' bootstrap intervals for the mean that resample the fitted units without
#' refitting.
#' @param data_categories
#' Output of `classify_human_overlap_fractions()` with the grouping, strata,
#' and order columns added.
#' @param group_columns
#' Character vector (at least one column) defining the summary groups.
#' @param strata_columns
#' Character vector of strata columns for the bootstrap within a group, or
#' `NULL`.
#' @param order_column
#' Column ordering units within a stratum for a moving-block bootstrap, or
#' `NULL` for independent resampling.
#' @param block_length
#' Block length of the moving-block bootstrap.
#' @param n_bootstrap
#' Number of bootstrap replicates.
#' @param seed
#' Integer random seed; the global random state is left unchanged.
#' @return
#' A tibble with the `group_columns`, `quantity`, `n_units`, `n_defined`,
#' `mean`, `lwr_95`, `upr_95`, `median`, `lwr_50`, `upr_50`,
#' `n_negative`, and `n_bootstrap`. `quantity` is each additive category of
#' `classify_human_overlap_fractions()`, `total_fraction`,
#' `demography_marginal`, `land_use_marginal`, `human_joint`,
#' `human_common`, and `overlap_share`.
#' @details
#' For each quantity except `overlap_share`, `mean` is the mean over units,
#' `lwr_95` and `upr_95` are the 2.5th and 97.5th percentiles of the
#' bootstrap means, `median`, `lwr_50`, and `upr_50` are the median and
#' quartiles over units, and `n_negative` counts units with a negative
#' value. Means of the additive categories add up to the mean total, so they
#' can be stacked; medians cannot.
#'
#' For `overlap_share`, `mean` is the pooled share
#' `sum(human_common) / sum(human_joint)` (`NA` when the denominator is not
#' positive), its interval comes from the same replicates, and the median,
#' quartiles, `n_defined`, and `n_negative` describe the unit-level shares
#' that are defined. Rows are resampled with
#' `build_bootstrap_row_indices()` within each group. When every replicate
#' of a group draws the same units (for example, a group of one unit, or a
#' moving-block bootstrap whose strata are no longer than the block length),
#' `lwr_95` and `upr_95` are `NA`. The intervals describe variation among
#' the fitted units only, not model uncertainty; no outcome classes are
#' derived from them.
#' @examples
#' \dontrun{
#' summarise_human_overlap_fractions(
#'   data_categories = categories,
#'   group_columns = c("profile_id", "region"),
#'   strata_columns = "climatezone"
#' )
#' }
summarise_human_overlap_fractions <- function(
  data_categories,
  group_columns,
  strata_columns = NULL,
  order_column = NULL,
  block_length = 1L,
  n_bootstrap = 1999L,
  seed = 1234L
) {
  vec_quantities <-
    c(
      "demography_unique", "land_use_unique", "demography_land_use",
      "demography_climate", "land_use_climate",
      "demography_land_use_climate", "human_structure", "climate_unique",
      "climate_structure", "structure_unique", "total_fraction",
      "demography_marginal", "land_use_marginal", "human_joint",
      "human_common"
    )

  assertthat::assert_that(
    is.data.frame(data_categories),
    is.character(group_columns),
    length(group_columns) > 0L,
    all(c(group_columns, strata_columns, order_column, vec_quantities,
      "overlap_share") %in% names(data_categories)),
    msg = "Overlap summary inputs do not satisfy the contract."
  )

  res <-
    data_categories |>
    dplyr::group_split(dplyr::across(dplyr::all_of(group_columns))) |>
    purrr::map(
      .f = ~ {
        data_group <- .x

        mat_values <-
          data_group |>
          dplyr::select(dplyr::all_of(vec_quantities)) |>
          as.matrix()

        vec_share <-
          dplyr::pull(data_group, "overlap_share")

        list_indices <-
          build_bootstrap_row_indices(
            data_source = data_group,
            n_bootstrap = n_bootstrap,
            seed = seed,
            strata_columns = strata_columns,
            order_column = order_column,
            block_length = block_length
          )

        # A group whose strata cannot be resampled differently (for
        #   example, every stratum shorter than the block length) gives the
        #   same replicate every time; its intervals are reported as NA.
        is_fixed_resample <-
          list_indices |>
          purrr::map_lgl(
            .f = ~ identical(sort(.x), sort(list_indices[[1]]))
          ) |>
          all()

        mat_boot_means <-
          list_indices |>
          purrr::map(
            .f = ~ colMeans(mat_values[.x, , drop = FALSE])
          ) |>
          unlist(use.names = FALSE) |>
          matrix(ncol = length(vec_quantities), byrow = TRUE)

        # The pooled share is a ratio of sums over units; it is undefined
        #   when the joint human fraction is not positive.
        vec_boot_share <-
          list_indices |>
          purrr::map_dbl(
            .f = ~ {
              value_joint <-
                sum(mat_values[.x, "human_joint"])

              dplyr::if_else(
                value_joint > 0,
                sum(mat_values[.x, "human_common"]) / value_joint,
                NA_real_
              )
            }
          )

        value_joint <-
          sum(mat_values[, "human_joint"])

        value_pooled_share <-
          dplyr::if_else(
            value_joint > 0,
            sum(mat_values[, "human_common"]) / value_joint,
            NA_real_
          )

        data_additive <-
          tibble::tibble(
            quantity = vec_quantities,
            n_units = nrow(data_group),
            n_defined = as.integer(colSums(is.finite(mat_values))),
            mean = as.numeric(colMeans(mat_values)),
            lwr_95 = purrr::map_dbl(
              seq_along(vec_quantities),
              ~ stats::quantile(
                mat_boot_means[, .x],
                probs = 0.025,
                na.rm = TRUE,
                names = FALSE
              )
            ),
            upr_95 = purrr::map_dbl(
              seq_along(vec_quantities),
              ~ stats::quantile(
                mat_boot_means[, .x],
                probs = 0.975,
                na.rm = TRUE,
                names = FALSE
              )
            ),
            median = purrr::map_dbl(
              seq_along(vec_quantities),
              ~ stats::quantile(
                mat_values[, .x],
                probs = 0.5,
                na.rm = TRUE,
                names = FALSE
              )
            ),
            lwr_50 = purrr::map_dbl(
              seq_along(vec_quantities),
              ~ stats::quantile(
                mat_values[, .x],
                probs = 0.25,
                na.rm = TRUE,
                names = FALSE
              )
            ),
            upr_50 = purrr::map_dbl(
              seq_along(vec_quantities),
              ~ stats::quantile(
                mat_values[, .x],
                probs = 0.75,
                na.rm = TRUE,
                names = FALSE
              )
            ),
            n_negative = as.integer(colSums(mat_values < 0, na.rm = TRUE))
          )

        vec_share_probs <-
          stats::quantile(
            vec_share,
            probs = c(0.5, 0.25, 0.75),
            na.rm = TRUE,
            names = FALSE
          )

        vec_boot_share_probs <-
          stats::quantile(
            vec_boot_share,
            probs = c(0.025, 0.975),
            na.rm = TRUE,
            names = FALSE
          )

        data_share <-
          tibble::tibble(
            quantity = "overlap_share",
            n_units = nrow(data_group),
            n_defined = as.integer(sum(is.finite(vec_share))),
            mean = value_pooled_share,
            lwr_95 = vec_boot_share_probs[1],
            upr_95 = vec_boot_share_probs[2],
            median = vec_share_probs[1],
            lwr_50 = vec_share_probs[2],
            upr_50 = vec_share_probs[3],
            n_negative = as.integer(sum(vec_share < 0, na.rm = TRUE))
          )

        data_quantities <-
          dplyr::bind_rows(data_additive, data_share) |>
          dplyr::mutate(
            dplyr::across(
              .cols = dplyr::all_of(c("lwr_95", "upr_95")),
              .fns = ~ replace(
                x = .x,
                list = is_fixed_resample,
                values = NA_real_
              )
            )
          )

        dplyr::bind_cols(
          data_group[1, group_columns, drop = FALSE],
          data_quantities
        )
      }
    ) |>
    dplyr::bind_rows() |>
    dplyr::mutate(n_bootstrap = as.integer(n_bootstrap))

  return(res)
}
