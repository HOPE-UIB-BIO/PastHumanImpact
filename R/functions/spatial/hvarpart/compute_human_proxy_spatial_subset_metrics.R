#' @title Compute the spatial H1 decision metric on record subsets
#' @description
#' Fit the dbMEM aggregation of one single-proxy spatial H1 run once on all
#' its estimable records (and once on the records without a negative
#' contribution) and re-estimate the overall adjusted balance of the
#' zero-truncated, signed, and exclude-negative profiles on record subsets,
#' keeping the dbMEMs selected in the full fits.
#' @param data_records
#' Estimable record balances of the run, in the contract of
#' `fit_human_proxy_spatial_decision_metric()`.
#' @param data_subsets
#' Data frame with columns `subset_id` and `model_id`, one row per record
#' kept in a subset (see `build_spatial_robustness_subsets()`).
#' @param n_bootstrap
#' Bootstrap replicates per subset and profile; `0` skips the intervals.
#' @param seed
#' Integer random seed for the dbMEM selection and the bootstraps.
#' @param ...
#' Further arguments passed to `fit_spatial_importance()`.
#' @return
#' A list with `metric`, one row per subset and profile with the columns of
#' `compute_spatial_importance_subset_balance()`; `full_estimates`, the
#' overall adjusted balance of each profile on all records (`profile`,
#' `adjusted_balance`, `n_records`); and `moran_diagnostics` of the two full
#' fits.
#' @details
#' The exclude-negative profile keeps records whose human, climate, and time
#' contributions are all non-negative, fits its own dbMEM selection, and
#' reports the zero-truncated balance of those records, as
#' `fit_human_proxy_spatial_decision_metric()` does; its subsets are the
#' intersections of each subset with those records.
#' @examples
#' \dontrun{
#' compute_human_proxy_spatial_subset_metrics(records, subsets, 0L)
#' }
compute_human_proxy_spatial_subset_metrics <- function(
  data_records,
  data_subsets,
  n_bootstrap = 0L,
  seed = 1234L,
  ...
) {
  assertthat::assert_that(
    is.data.frame(data_records),
    all(c("model_id", "human", "climate", "time") %in%
      names(data_records)),
    is.data.frame(data_subsets),
    all(c("subset_id", "model_id") %in% names(data_subsets)),
    is.numeric(n_bootstrap),
    length(n_bootstrap) == 1L,
    is.numeric(seed),
    length(seed) == 1L,
    msg = "Spatial subset-metric inputs do not satisfy the contract."
  )

  list_extra <-
    rlang::list2(...)

  res_fit_all <-
    rlang::exec(
      fit_spatial_importance,
      data_records = data_records,
      seed = as.integer(seed),
      !!!list_extra
    )

  data_non_negative <-
    data_records |>
    dplyr::filter(
      .data[["human"]] >= 0,
      .data[["climate"]] >= 0,
      .data[["time"]] >= 0
    )

  res_fit_non_negative <-
    rlang::exec(
      fit_spatial_importance,
      data_records = data_non_negative,
      seed = as.integer(seed),
      !!!list_extra
    )

  data_subsets_non_negative <-
    data_subsets |>
    dplyr::filter(
      .data[["model_id"]] %in% dplyr::pull(data_non_negative, "model_id")
    )

  data_metric_all <-
    c("zero_truncated", "signed") |>
    purrr::map(
      .f = ~ compute_spatial_importance_subset_balance(
        data_records = data_records,
        result_spatial_importance = res_fit_all,
        data_subsets = data_subsets,
        profile = .x,
        n_bootstrap = n_bootstrap,
        seed = seed
      )
    ) |>
    dplyr::bind_rows()

  data_metric_non_negative <-
    compute_spatial_importance_subset_balance(
      data_records = data_non_negative,
      result_spatial_importance = res_fit_non_negative,
      data_subsets = data_subsets_non_negative,
      profile = "zero_truncated",
      n_bootstrap = n_bootstrap,
      seed = seed
    ) |>
    dplyr::mutate(profile = "exclude_negative")

  data_full_estimates <-
    dplyr::bind_rows(
      res_fit_all[["estimates"]] |>
        dplyr::filter(.data[["aggregation_level"]] == "overall"),
      res_fit_non_negative[["estimates"]] |>
        dplyr::filter(
          .data[["aggregation_level"]] == "overall",
          .data[["profile"]] == "zero_truncated"
        ) |>
        dplyr::mutate(profile = "exclude_negative")
    ) |>
    dplyr::select(
      dplyr::all_of(c("profile", "adjusted_balance", "n_records"))
    )

  res <-
    list(
      metric = dplyr::bind_rows(data_metric_all, data_metric_non_negative),
      full_estimates = data_full_estimates,
      moran_diagnostics = dplyr::bind_rows(
        res_fit_all[["moran_diagnostics"]],
        res_fit_non_negative[["moran_diagnostics"]] |>
          dplyr::filter(.data[["profile"]] == "zero_truncated") |>
          dplyr::mutate(profile = "exclude_negative")
      )
    )

  return(res)
}
