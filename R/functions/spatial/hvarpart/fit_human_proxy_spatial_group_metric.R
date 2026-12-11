#' @title Fit the spatial H1 balance per continental group for one run
#' @description
#' Fit the dbMEM-controlled aggregation of record-level human-climate
#' balances of one human-proxy run and return the zero-truncated adjusted
#' balance with a 95 % bootstrap interval overall and per continental group.
#' @param data_records
#' Estimable record balances of the run (see
#' `filter_estimable_balance_records()`) with the columns required by
#' `fit_spatial_importance()`.
#' @param n_bootstrap
#' Number of bootstrap replicates.
#' @param seed
#' Integer random seed for the dbMEM selection and the bootstrap.
#' @param ...
#' Further arguments passed to `fit_spatial_importance()`.
#' @return
#' The tibble of `compute_spatial_importance_bootstrap_by_group()` for the
#' zero-truncated profile, with the integer column `n_human_dominant` (the
#' records of the row with a positive zero-truncated balance) added after
#' `n_records`.
#' @details
#' The aggregation is fitted with the same arguments and seed as in
#' `fit_human_proxy_spatial_decision_metric()`, so the dbMEM selection, the
#' overall estimate, and the overall interval equal those of the zero-
#' truncated decision metric of the same records.
#' @examples
#' \dontrun{
#' fit_human_proxy_spatial_group_metric(
#'   data_records = records,
#'   permutations = 999L
#' )
#' }
fit_human_proxy_spatial_group_metric <- function(
  data_records,
  n_bootstrap = 1999L,
  seed = 1234L,
  ...
) {
  vec_required <-
    c(
      "model_id", "long", "lat", "region", "climatezone",
      "signed_difference", "signed_weight", "zero_balance", "zero_weight"
    )

  assertthat::assert_that(
    is.data.frame(data_records),
    all(vec_required %in% names(data_records)),
    nrow(data_records) > 0L,
    !anyDuplicated(data_records[["model_id"]]),
    msg = stringr::str_c(
      "'data_records' must be a data frame with rows, unique model_id, ",
      "and the columns ",
      stringr::str_c(vec_required, collapse = ", "),
      "."
    )
  )

  assertthat::assert_that(
    all(is.finite(data_records[["zero_balance"]])),
    all(data_records[["zero_weight"]] > 0),
    msg = stringr::str_c(
      "'data_records' must hold finite zero_balance values and positive ",
      "zero_weight values."
    )
  )

  assertthat::assert_that(
    is.numeric(n_bootstrap),
    length(n_bootstrap) == 1L,
    n_bootstrap >= 1,
    msg = "'n_bootstrap' must be one number of at least 1."
  )

  assertthat::assert_that(
    is.numeric(seed),
    length(seed) == 1L,
    msg = "'seed' must be one number."
  )

  list_extra <-
    rlang::list2(...)

  res_fit <-
    rlang::exec(
      fit_spatial_importance,
      data_records = data_records,
      seed = as.integer(seed),
      !!!list_extra
    )

  data_intervals <-
    compute_spatial_importance_bootstrap_by_group(
      data_records = data_records,
      result_spatial_importance = res_fit,
      profile = "zero_truncated",
      n_bootstrap = n_bootstrap,
      seed = seed
    )

  vec_positive <-
    data_records[["zero_balance"]] > 0

  vec_group <-
    as.character(data_records[["region"]])

  vec_n_human_dominant <-
    dplyr::pull(data_intervals, "region") |>
    purrr::map_int(
      .f = ~ {
        if (
          identical(.x, "All")
        ) {
          sum(vec_positive)
        } else {
          sum(vec_positive[vec_group == .x])
        }
      }
    )

  res <-
    data_intervals |>
    dplyr::mutate(
      n_human_dominant = vec_n_human_dominant,
      .after = "n_records"
    )

  return(res)
}
