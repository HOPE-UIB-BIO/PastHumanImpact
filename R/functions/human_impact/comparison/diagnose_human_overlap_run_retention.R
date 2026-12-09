#' @title Diagnose record retention across the overlap runs of spatial H1
#' @description
#' Collect the record statuses of every record-level overlap run and of its
#' two single-proxy runs, and compare them with
#' `diagnose_human_overlap_record_retention()`.
#' @param data_specifications
#' Output of `build_human_overlap_specifications()` with columns `model_id`,
#' `analytical_unit`, `demography_profile_id`, and `land_use_profile_id`.
#' @param list_overlap_results
#' Named list of the public tables of each overlap run, named by overlap
#' profile ID; `table_h1_overlap_status` (columns `profile_id`,
#' `dataset_id`, and `status`) is used.
#' @param list_single_status
#' Named list of single-proxy status tables (columns `dataset_id` and
#' `status`), named by single-proxy profile ID.
#' @param data_meta
#' Record metadata with columns `dataset_id` and `region` (the continental
#' group).
#' @return
#' The list returned by `diagnose_human_overlap_record_retention()`
#' (`records` and `summary`) for the overlap runs whose `analytical_unit` is
#' `"within_dataset"`.
#' @details
#' Each overlap run is compared with the single-proxy runs named in its
#' specification row: `demography_profile_id` gives the `demography`
#' statuses and `land_use_profile_id` the `land_use` statuses.
#' @examples
#' \dontrun{
#' diagnose_human_overlap_run_retention(
#'   data_specifications = specifications,
#'   list_overlap_results = overlap_results,
#'   list_single_status = single_status,
#'   data_meta = meta
#' )
#' }
diagnose_human_overlap_run_retention <- function(
  data_specifications,
  list_overlap_results,
  list_single_status,
  data_meta
) {
  assertthat::assert_that(
    is.data.frame(data_specifications),
    all(c(
      "model_id", "analytical_unit", "demography_profile_id",
      "land_use_profile_id"
    ) %in% names(data_specifications)),
    is.list(list_overlap_results),
    is.list(list_single_status),
    msg = "Overlap retention inputs do not satisfy the contract."
  )

  data_record_specs <-
    data_specifications |>
    dplyr::filter(.data[["analytical_unit"]] == "within_dataset")

  vec_record_profiles <-
    dplyr::pull(data_record_specs, "model_id")

  vec_single_profiles <-
    c(
      dplyr::pull(data_record_specs, "demography_profile_id"),
      dplyr::pull(data_record_specs, "land_use_profile_id")
    )

  assertthat::assert_that(
    all(vec_record_profiles %in% names(list_overlap_results)),
    all(vec_single_profiles %in% names(list_single_status)),
    msg = "Overlap retention inputs do not satisfy the contract."
  )

  data_single_status <-
    data_record_specs |>
    dplyr::select(
      dplyr::all_of(c(
        "model_id", "demography_profile_id", "land_use_profile_id"
      ))
    ) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(c(
        "demography_profile_id", "land_use_profile_id"
      )),
      names_to = "proxy_role",
      values_to = "single_profile_id"
    ) |>
    dplyr::mutate(
      proxy_role = stringr::str_remove(
        .data[["proxy_role"]],
        "_profile_id$"
      ),
      status_table = purrr::map(
        .x = .data[["single_profile_id"]],
        .f = ~ list_single_status[[.x]] |>
          dplyr::select(dplyr::all_of(c("dataset_id", "status")))
      )
    ) |>
    tidyr::unnest("status_table") |>
    dplyr::rename(profile_id = "model_id") |>
    dplyr::select(
      dplyr::all_of(c("profile_id", "proxy_role", "dataset_id", "status"))
    )

  data_overlap_status <-
    list_overlap_results[vec_record_profiles] |>
    purrr::map("table_h1_overlap_status") |>
    dplyr::bind_rows() |>
    dplyr::select(dplyr::all_of(c("profile_id", "dataset_id", "status")))

  res <-
    diagnose_human_overlap_record_retention(
      data_overlap_status = data_overlap_status,
      data_single_status = data_single_status,
      data_meta = data_meta
    )

  return(res)
}
