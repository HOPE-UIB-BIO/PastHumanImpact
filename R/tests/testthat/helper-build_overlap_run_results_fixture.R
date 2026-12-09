#' @title Build a fixture of overlap run results for the summary functions
#' @description
#' Two overlap runs, one of records (spatial H1) and one of
#' continental-group-by-age units (temporal H1), with their specifications,
#' public tables, single-proxy statuses, record metadata, and shared units.
#' @return
#' A list with `specifications`, `results`, `single_status`, `meta`, and
#' `shared_units`.
#' @examples
#' \dontrun{
#' build_overlap_run_results_fixture()
#' }
build_overlap_run_results_fixture <- function() {
  data_specifications <-
    tibble::tibble(
      model_id = c("rec_ov", "slice_ov"),
      analytical_unit = c("within_dataset", "time_slice"),
      demography_profile_id = c("rec_spd", "slice_spd"),
      land_use_profile_id = c("rec_kk10", "slice_kk10")
    )

  data_record_categories <-
    tibble::tibble(
      profile_id = "rec_ov",
      dataset_id = c("1", "2", "3"),
      human_common = c(0.1, 0.2, 0.3)
    )

  data_slice_categories <-
    tibble::tibble(
      profile_id = "slice_ov",
      region = c("Europe", "Europe", "Asia"),
      age = c(1000, 2000, 1000),
      human_common = c(0.4, 0.5, 0.6)
    )

  list_results <-
    list(
      rec_ov = list(
        table_h1_overlap_status = tibble::tibble(
          profile_id = "rec_ov",
          dataset_id = c("1", "2", "3"),
          status = c("estimated", "insufficient_residual_df", "estimated"),
          n_samples = 10L
        ),
        table_h1_overlap_categories = data_record_categories,
        table_h1_overlap_correlation = tibble::tibble(
          profile_id = "rec_ov",
          dataset_id = c("1", "2", "3"),
          n_pairs = 10L,
          correlation = c(0.2, 0.4, NA)
        )
      ),
      slice_ov = list(
        table_h1_overlap_status = tibble::tibble(
          profile_id = "slice_ov",
          region = c("Europe", "Europe", "Asia"),
          age = c(1000, 2000, 1000),
          status = "estimated"
        ),
        table_h1_overlap_categories = data_slice_categories,
        table_h1_overlap_correlation = tibble::tibble(
          profile_id = "slice_ov",
          region = c("Europe", "Europe", "Asia"),
          age = c(1000, 2000, 1000),
          correlation = c(0.6, 0.8, 0.9)
        )
      )
    )

  list_single_status <-
    list(
      rec_spd = tibble::tibble(
        dataset_id = c("1", "2", "3"),
        status = "estimated"
      ),
      rec_kk10 = tibble::tibble(
        dataset_id = c("1", "2", "3"),
        status = c("estimated", "estimated", "insufficient_unique_ages")
      )
    )

  data_meta <-
    tibble::tibble(
      dataset_id = c("1", "2", "3"),
      region = c("Europe", "Europe", "Asia"),
      climatezone = c("TMP", "CDS", "TMP")
    )

  data_shared_units <-
    tibble::tibble(
      analysis = c("spatial_h1", "spatial_h1", "temporal_h1"),
      dataset_id = c("1", "3", NA),
      region = c("Europe", "Asia", "Europe"),
      age = c(NA, NA, 2000)
    )

  res <-
    list(
      specifications = data_specifications,
      results = list_results,
      single_status = list_single_status,
      meta = data_meta,
      shared_units = data_shared_units
    )

  return(res)
}
