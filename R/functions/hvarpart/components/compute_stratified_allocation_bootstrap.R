#' @title Bootstrap the pooled human-minus-climate allocation over groups
#' @description
#' Compute percentile intervals for the pooled human-minus-climate allocation
#' of independent analytical units by resampling units with replacement
#' within strata (continental regions by default).
#' @param data_units
#' Data frame with one row per estimable unit and columns named by
#' `strata_column`, `human`, `climate`, and `space`.
#' @param profile
#' Character vector of profiles passed to
#' `compute_pooled_human_climate_allocation()`.
#' @param n_bootstrap
#' Number of bootstrap replicates.
#' @param seed
#' Integer random seed; the global random state is left unchanged.
#' @param strata_column
#' Name of the column defining the strata.
#' @return
#' A tibble with one row per profile and columns `profile`, `lwr_95` and
#' `upr_95` (2.5th and 97.5th percentiles of the replicate pooled
#' differences), `n_bootstrap`, and `n_failed_replicates` (replicates
#' without a finite pooled difference).
#' @details
#' Each replicate draws, within every stratum with `n` units, `n` units with
#' replacement, and pools all drawn units with
#' `compute_pooled_human_climate_allocation()`, so profile filters are
#' applied within each replicate. The unit-level fits are held fixed. A
#' stratum with a single unit contributes the same unit to every replicate.
#' @examples
#' \dontrun{
#' compute_stratified_allocation_bootstrap(
#'   data_units = data_units,
#'   profile = "zero_truncated"
#' )
#' }
compute_stratified_allocation_bootstrap <- function(
  data_units,
  profile = c("zero_truncated", "signed", "exclude_negative"),
  n_bootstrap = 1999L,
  seed = 1234L,
  strata_column = "region"
) {
  assertthat::assert_that(
    is.data.frame(data_units),
    assertthat::is.string(strata_column),
    all(c(strata_column, "human", "climate", "space") %in%
      names(data_units)),
    nrow(data_units) > 0L,
    is.character(profile),
    length(profile) > 0L,
    is.numeric(n_bootstrap),
    length(n_bootstrap) == 1L,
    n_bootstrap >= 1,
    is.numeric(seed),
    length(seed) == 1L,
    msg = "Stratified bootstrap inputs do not satisfy the contract."
  )

  list_strata_rows <-
    split(
      seq_len(nrow(data_units)),
      as.character(data_units[[strata_column]])
    )

  mat_replicates <-
    withr::with_seed(
      seed = seed,
      code = purrr::map(
        seq_len(n_bootstrap),
        .f = ~ {
          vec_rows <-
            list_strata_rows |>
            purrr::map(
              .f = ~ .x[sample.int(n = length(.x), replace = TRUE)]
            ) |>
            unlist(use.names = FALSE)

          compute_pooled_human_climate_allocation(
            data_units = data_units[vec_rows, ],
            profile = profile
          ) |>
            dplyr::pull("pooled_difference")
        }
      )
    ) |>
    unlist(use.names = FALSE) |>
    matrix(ncol = length(profile), byrow = TRUE)

  res <-
    seq_along(profile) |>
    purrr::map(
      .f = ~ {
        vec_values <-
          mat_replicates[, .x]

        vec_finite <-
          vec_values[is.finite(vec_values)]

        vec_interval <-
          if (
            length(vec_finite) == 0L
          ) {
            c(NA_real_, NA_real_)
          } else {
            stats::quantile(
              vec_finite,
              probs = c(0.025, 0.975),
              names = FALSE
            )
          }

        tibble::tibble(
          profile = profile[.x],
          lwr_95 = vec_interval[1],
          upr_95 = vec_interval[2],
          n_bootstrap = as.integer(n_bootstrap),
          n_failed_replicates = as.integer(sum(!is.finite(vec_values)))
        )
      }
    ) |>
    dplyr::bind_rows()

  return(res)
}
