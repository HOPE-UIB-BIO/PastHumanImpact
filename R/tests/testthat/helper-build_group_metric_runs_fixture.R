#' @title Build per-group metric runs for one spatial and one temporal run
#' @description
#' One spatial run (SPD, 40 records: 37 in group `A`, 3 in group `B`) and
#' one temporal run (SPD, 12 units: 10 in `A`, 2 in `B`), each with a
#' `metric` list column shaped like the outputs of
#' `fit_human_proxy_spatial_group_metric()` and
#' `summarise_human_proxy_temporal_group_metric()`. The spatial overall
#' interval lies above zero, the temporal overall interval below zero, and
#' the temporal interval of group `A` is missing.
#' @return
#' A list with elements `spatial` and `temporal`, each a tibble with one
#' row and columns `analysis`, `record_set`, `gridded_support`,
#' `age_window`, `profile_id`, `human_proxy`, `proxy_support`, and
#' `metric`.
#' @examples
#' \dontrun{
#' build_group_metric_runs_fixture()
#' }
build_group_metric_runs_fixture <- function() {
  data_metric_spatial <-
    tibble::tibble(
      profile = "zero_truncated",
      aggregation_level = c("overall", "region", "region"),
      region = c("All", "A", "B"),
      adjusted_balance = c(0.2, -0.05, 0.1),
      lwr_95 = c(0.1, -0.2, -0.5),
      upr_95 = c(0.3, 0.1, 0.4),
      n_records = c(40L, 37L, 3L),
      n_human_dominant = c(25L, 23L, 2L),
      n_strata = c(5L, 4L, 1L),
      n_bootstrap = 99L,
      n_failed_replicates = 0L
    )

  data_metric_temporal <-
    tibble::tibble(
      profile = "zero_truncated",
      aggregation_level = c("overall", "region", "region"),
      region = c("All", "A", "B"),
      pooled_difference = c(-0.25, -0.3, 0.1),
      lwr_95 = c(-0.4, NA, 0.1),
      upr_95 = c(-0.1, NA, 0.1),
      mean_difference = c(-0.2, -0.25, 0.1),
      n_units = c(12L, 10L, 2L),
      n_human_greater = c(3L, 2L, 1L),
      n_bootstrap = 99L,
      n_failed_replicates = c(0L, 99L, 0L)
    )

  data_run_spatial <-
    tibble::tibble(
      analysis = "spatial_h1",
      record_set = "shared_records",
      gridded_support = "spd_buffer",
      age_window = "common_cohort",
      profile_id = "within_dataset_spd",
      human_proxy = "spd",
      proxy_support = "spd_buffer",
      metric = list(data_metric_spatial)
    )

  data_run_temporal <-
    tibble::tibble(
      analysis = "temporal_h1",
      record_set = "shared_records",
      gridded_support = "spd_buffer",
      age_window = "common_cohort",
      profile_id = "time_slice_spd",
      human_proxy = "spd",
      proxy_support = "spd_buffer",
      metric = list(data_metric_temporal)
    )

  res <-
    list(
      spatial = data_run_spatial,
      temporal = data_run_temporal
    )

  return(res)
}
