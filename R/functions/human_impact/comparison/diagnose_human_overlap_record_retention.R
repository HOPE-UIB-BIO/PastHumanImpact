#' @title Diagnose which records the overlap model keeps or drops
#' @description
#' Compare the status of every record in the demography and land-use overlap
#' model with its statuses in the two single-proxy runs, to report the
#' records lost because the overlap model has one more predictor.
#' @param data_overlap_status
#' Record statuses of the overlap model with columns `profile_id`,
#' `dataset_id`, and `status`.
#' @param data_single_status
#' Record statuses of the single-proxy runs with columns `profile_id` (the
#' overlap profile they are compared with), `proxy_role` (`"demography"` or
#' `"land_use"`), `dataset_id`, and `status`.
#' @param data_meta
#' Record metadata with columns `dataset_id` and `region`.
#' @param overlap_estimable_statuses
#' Statuses of an estimable overlap model.
#' @param single_estimable_statuses
#' Statuses of an estimable single-proxy model.
#' @return
#' A list with `records` (one row per profile and record: `profile_id`,
#' `dataset_id`, `region`, `overlap_status`, `demography_status`,
#' `land_use_status`, `is_estimable_overlap`, `is_estimable_both_single`,
#' and `retention_class`) and `summary` (`profile_id`, `region`,
#' `retention_class`, `overlap_status`, `n_records`, with `region = "all"`
#' rows for every profile).
#' @details
#' `retention_class` is `"estimable_in_all_models"`,
#' `"dropped_by_overlap_model"` (estimable in both single-proxy runs but not
#' in the overlap model), `"estimable_only_in_overlap_model"`, or
#' `"not_estimable_in_both_single_proxy_runs"`. A record missing from a
#' single-proxy run counts as not estimable there.
#' @examples
#' \dontrun{
#' diagnose_human_overlap_record_retention(
#'   data_overlap_status = overlap_status,
#'   data_single_status = single_status,
#'   data_meta = meta
#' )
#' }
diagnose_human_overlap_record_retention <- function(
  data_overlap_status,
  data_single_status,
  data_meta,
  overlap_estimable_statuses = "estimated",
  single_estimable_statuses = c(
    "estimated",
    "estimated_residual_temporal_dependence"
  )
) {
  assertthat::assert_that(
    is.data.frame(data_overlap_status),
    all(c("profile_id", "dataset_id", "status") %in%
      names(data_overlap_status)),
    !anyDuplicated(data_overlap_status[c("profile_id", "dataset_id")]),
    is.data.frame(data_single_status),
    all(c("profile_id", "proxy_role", "dataset_id", "status") %in%
      names(data_single_status)),
    all(data_single_status[["proxy_role"]] %in% c("demography", "land_use")),
    !anyDuplicated(
      data_single_status[c("profile_id", "proxy_role", "dataset_id")]
    ),
    is.data.frame(data_meta),
    all(c("dataset_id", "region") %in% names(data_meta)),
    !anyDuplicated(data_meta[["dataset_id"]]),
    is.character(overlap_estimable_statuses),
    is.character(single_estimable_statuses),
    msg = "Overlap retention inputs do not satisfy the contract."
  )

  data_single_wide <-
    data_single_status |>
    dplyr::select(
      dplyr::all_of(c("profile_id", "proxy_role", "dataset_id", "status"))
    ) |>
    tidyr::pivot_wider(
      names_from = "proxy_role",
      values_from = "status",
      names_glue = "{proxy_role}_status"
    )

  vec_missing_roles <-
    setdiff(c("demography_status", "land_use_status"), names(data_single_wide))

  data_single_complete <-
    data_single_wide |>
    dplyr::mutate(
      !!!rlang::set_names(
        as.list(rep(NA_character_, length(vec_missing_roles))),
        vec_missing_roles
      )
    )

  data_records <-
    data_overlap_status |>
    dplyr::select(dplyr::all_of(c("profile_id", "dataset_id", "status"))) |>
    dplyr::rename(overlap_status = "status") |>
    dplyr::left_join(
      data_meta |>
        dplyr::select(dplyr::all_of(c("dataset_id", "region"))),
      by = dplyr::join_by("dataset_id"),
      relationship = "many-to-one"
    ) |>
    dplyr::left_join(
      data_single_complete,
      by = dplyr::join_by("profile_id", "dataset_id"),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      is_estimable_overlap =
        .data[["overlap_status"]] %in% overlap_estimable_statuses,
      is_estimable_both_single =
        .data[["demography_status"]] %in% single_estimable_statuses &
          .data[["land_use_status"]] %in% single_estimable_statuses,
      retention_class = dplyr::case_when(
        .data[["is_estimable_overlap"]] &
          .data[["is_estimable_both_single"]] ~ "estimable_in_all_models",
        .data[["is_estimable_both_single"]] ~ "dropped_by_overlap_model",
        .data[["is_estimable_overlap"]] ~ "estimable_only_in_overlap_model",
        .default = "not_estimable_in_both_single_proxy_runs"
      )
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "profile_id", "dataset_id", "region", "overlap_status",
        "demography_status", "land_use_status", "is_estimable_overlap",
        "is_estimable_both_single", "retention_class"
      ))
    )

  data_summary <-
    dplyr::bind_rows(
      data_records,
      data_records |>
        dplyr::mutate(region = "all")
    ) |>
    dplyr::count(
      .data[["profile_id"]],
      .data[["region"]],
      .data[["retention_class"]],
      .data[["overlap_status"]],
      name = "n_records"
    )

  res <-
    list(
      records = data_records,
      summary = data_summary
    )

  return(res)
}
