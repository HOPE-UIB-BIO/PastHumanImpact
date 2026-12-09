#' @title Compute dbMEM-adjusted balances on record subsets
#' @description
#' Re-estimate the overall dbMEM-adjusted human-minus-climate balance of a
#' fitted spatial importance aggregation on subsets of its records (for
#' example spatially thinned sets or sets omitting one region), keeping the
#' dbMEMs selected in the full fit, with an optional percentile bootstrap.
#' @param data_records
#' The records passed to `fit_spatial_importance()`, in the same order, with
#' columns `model_id`, `region`, `climatezone`, and the response and weight
#' columns of `profile`.
#' @param result_spatial_importance
#' Output of `fit_spatial_importance()` for `data_records`.
#' @param data_subsets
#' Data frame with columns `subset_id` and `model_id`, one row per record
#' kept in a subset.
#' @param profile
#' `"zero_truncated"` (response `zero_balance`, weight `zero_weight`) or
#' `"signed"` (response `signed_difference`, weight `signed_weight`).
#' @param n_bootstrap
#' Number of bootstrap replicates per subset; `0` skips the interval.
#' @param seed
#' Integer random seed for the bootstrap; the global random state is left
#' unchanged.
#' @return
#' A tibble with one row per subset and columns `subset_id`, `profile`,
#' `adjusted_balance`, `lwr_95`, `upr_95`, `n_records`,
#' `n_human_dominant` (records with a positive response), `n_bootstrap`, and
#' `n_failed_replicates`.
#' @details
#' The design matches `compute_spatial_importance_bootstrap()`: one
#' intercept per region-by-climate-zone stratum plus the selected dbMEMs,
#' and the balance is the weighted mean prediction with every dbMEM set to
#' zero. Columns that are constant zero in a subset (an omitted stratum or
#' the dbMEMs of an omitted region) have no coefficient and drop out. The
#' function first refits all records and stops with an error unless this
#' reproduces the stored overall estimate. Bootstrap replicates resample
#' records with replacement within the strata of the subset.
#' @examples
#' \dontrun{
#' res_fit <- fit_spatial_importance(records)
#' compute_spatial_importance_subset_balance(
#'   records, res_fit, subsets, "zero_truncated"
#' )
#' }
compute_spatial_importance_subset_balance <- function(
  data_records,
  result_spatial_importance,
  data_subsets,
  profile = c("zero_truncated", "signed"),
  n_bootstrap = 0L,
  seed = 1234L
) {
  profile <-
    match.arg(profile)

  vec_profile_columns <-
    switch(
      profile,
      zero_truncated = c(response = "zero_balance", weight = "zero_weight"),
      signed = c(response = "signed_difference", weight = "signed_weight")
    )

  assertthat::assert_that(
    is.data.frame(data_records),
    all(c("model_id", "region", "climatezone", vec_profile_columns) %in%
      names(data_records)),
    !anyDuplicated(data_records[["model_id"]]),
    is.list(result_spatial_importance),
    all(c("dbmem", "selection", "estimates") %in%
      names(result_spatial_importance)),
    is.data.frame(data_subsets),
    all(c("subset_id", "model_id") %in% names(data_subsets)),
    all(data_subsets[["model_id"]] %in% data_records[["model_id"]]),
    is.numeric(n_bootstrap),
    length(n_bootstrap) == 1L,
    n_bootstrap >= 0,
    is.numeric(seed),
    length(seed) == 1L,
    msg = "Spatial subset-balance inputs do not satisfy the contract."
  )

  data_basis <-
    result_spatial_importance[["dbmem"]][["basis"]]

  vec_selected <-
    result_spatial_importance[["selection"]][["selected_names"]]

  assertthat::assert_that(
    nrow(data_basis) == nrow(data_records),
    all(vec_selected %in% names(data_basis)),
    msg = "Spatial subset-balance inputs do not satisfy the contract."
  )

  vec_stratum <-
    interaction(
      data_records[["region"]],
      data_records[["climatezone"]],
      drop = TRUE,
      lex.order = TRUE
    )

  mat_strata <-
    stats::model.matrix(~ 0 + vec_stratum)

  mat_mem <-
    as.matrix(data_basis[vec_selected])

  mat_design <-
    cbind(mat_strata, mat_mem)

  mat_design_adjusted <-
    cbind(mat_strata, mat_mem * 0)

  vec_response <-
    data_records[[vec_profile_columns[["response"]]]]

  vec_weight <-
    data_records[[vec_profile_columns[["weight"]]]]

  value_full <-
    compute_adjusted_balance_estimate(
      mat_design = mat_design,
      mat_design_adjusted = mat_design_adjusted,
      vec_response = vec_response,
      vec_weight = vec_weight
    )

  value_stored <-
    result_spatial_importance[["estimates"]] |>
    dplyr::filter(
      .data[["aggregation_level"]] == "overall",
      .data[["profile"]] == .env[["profile"]]
    ) |>
    dplyr::pull("adjusted_balance")

  if (
    length(value_stored) != 1L ||
      !isTRUE(abs(value_stored - value_full) < 1e-8)
  ) {
    cli::cli_abort(
      c(
        "The refitted aggregation does not reproduce the stored estimate.",
        "x" = "Stored {value_stored}; refitted {value_full}."
      )
    )
  }

  vec_subsets <-
    unique(data_subsets[["subset_id"]])

  res <-
    vec_subsets |>
    purrr::map(
      .f = ~ {
        value_subset <- .x

        vec_rows <-
          data_subsets |>
          dplyr::filter(.data[["subset_id"]] == value_subset) |>
          dplyr::pull("model_id") |>
          match(data_records[["model_id"]]) |>
          sort()

        value_estimate <-
          compute_adjusted_balance_estimate(
            mat_design = mat_design[vec_rows, , drop = FALSE],
            mat_design_adjusted = mat_design_adjusted[vec_rows, , drop = FALSE],
            vec_response = vec_response[vec_rows],
            vec_weight = vec_weight[vec_rows]
          )

        list_strata_rows <-
          split(vec_rows, droplevels(vec_stratum[vec_rows]))

        vec_replicates <-
          if (
            n_bootstrap == 0
          ) {
            numeric(0)
          } else {
            withr::with_seed(
              seed = seed,
              code = purrr::map_dbl(
                seq_len(n_bootstrap),
                .f = ~ {
                  vec_boot_rows <-
                    list_strata_rows |>
                    purrr::map(
                      .f = ~ .x[
                        sample.int(length(.x), length(.x), replace = TRUE)
                      ]
                    ) |>
                    unlist(use.names = FALSE)

                  compute_adjusted_balance_estimate(
                    mat_design = mat_design[vec_boot_rows, , drop = FALSE],
                    mat_design_adjusted =
                      mat_design_adjusted[vec_boot_rows, , drop = FALSE],
                    vec_response = vec_response[vec_boot_rows],
                    vec_weight = vec_weight[vec_boot_rows]
                  )
                }
              )
            )
          }

        vec_finite <-
          vec_replicates[is.finite(vec_replicates)]

        vec_interval <-
          if (
            length(vec_finite) == 0L
          ) {
            c(NA_real_, NA_real_)
          } else {
            stats::quantile(vec_finite, probs = c(0.025, 0.975), names = FALSE)
          }

        tibble::tibble(
          subset_id = value_subset,
          profile = profile,
          adjusted_balance = value_estimate,
          lwr_95 = vec_interval[1],
          upr_95 = vec_interval[2],
          n_records = length(vec_rows),
          n_human_dominant = as.integer(sum(vec_response[vec_rows] > 0)),
          n_bootstrap = as.integer(n_bootstrap),
          n_failed_replicates = as.integer(sum(!is.finite(vec_replicates)))
        )
      }
    ) |>
    dplyr::bind_rows()

  return(res)
}
