#' @title Select the human-proxy runs that get per-group intervals
#' @description
#' List the runs whose continental-group balances are estimated: the main
#' proxies on their shared units in the common cohort at one gridded
#' support, and every proxy on all its units in its native window at the
#' chosen supports.
#' @param data_comparison_runs
#' Runs of the comparison sets, with columns `gridded_support`,
#' `profile_id`, `analysis`, `human_proxy`, `proxy_support`, and
#' `age_window`.
#' @param data_runs
#' All human-proxy runs, with columns `profile_id`, `analysis`,
#' `human_proxy`, `proxy_support`, and `age_window`.
#' @param data_support_map
#' Map from proxy support to gridded support, with columns `human_proxy`,
#' `proxy_support`, and `gridded_support`.
#' @param comparison_support
#' Gridded support of the common-cohort comparison set to use.
#' @param native_supports
#' Gridded supports of the native-window runs to use.
#' @return
#' A tibble with columns `gridded_support`, `profile_id`, `analysis`,
#' `human_proxy`, `proxy_support`, `age_window`, and `record_set`
#' (`"shared_records"` for the common-cohort runs, `"all_records"` for the
#' native-window runs), common-cohort runs first.
#' @details
#' A native-window run is kept when its proxy support maps to one of
#' `native_supports`; the function stops with an error when a proxy support
#' maps to more than one of them.
#' @examples
#' \dontrun{
#' select_human_proxy_group_metric_runs(
#'   data_comparison_runs = data_h1_proxy_comparison_runs,
#'   data_runs = data_h1_proxy_runs,
#'   data_support_map = config_h1_proxy_outcomes[["support_map"]],
#'   comparison_support = "spd_buffer",
#'   native_supports = c("spd_buffer", "not_applicable")
#' )
#' }
select_human_proxy_group_metric_runs <- function(
  data_comparison_runs,
  data_runs,
  data_support_map,
  comparison_support,
  native_supports
) {
  vec_run_columns <-
    c("profile_id", "analysis", "human_proxy", "proxy_support", "age_window")

  vec_output_columns <-
    c("gridded_support", vec_run_columns, "record_set")

  assertthat::assert_that(
    is.data.frame(data_comparison_runs),
    all(c("gridded_support", vec_run_columns) %in%
      names(data_comparison_runs)),
    msg = stringr::str_c(
      "'data_comparison_runs' must be a data frame with the columns ",
      "gridded_support, profile_id, analysis, human_proxy, proxy_support, ",
      "and age_window."
    )
  )

  assertthat::assert_that(
    is.data.frame(data_runs),
    all(vec_run_columns %in% names(data_runs)),
    msg = stringr::str_c(
      "'data_runs' must be a data frame with the columns profile_id, ",
      "analysis, human_proxy, proxy_support, and age_window."
    )
  )

  assertthat::assert_that(
    is.data.frame(data_support_map),
    all(c("human_proxy", "proxy_support", "gridded_support") %in%
      names(data_support_map)),
    msg = stringr::str_c(
      "'data_support_map' must be a data frame with the columns ",
      "human_proxy, proxy_support, and gridded_support."
    )
  )

  assertthat::assert_that(
    assertthat::is.string(comparison_support),
    msg = "'comparison_support' must be one string."
  )

  assertthat::assert_that(
    is.character(native_supports),
    length(native_supports) > 0L,
    msg = "'native_supports' must be a non-empty character vector."
  )

  data_shared_runs <-
    data_comparison_runs |>
    dplyr::filter(
      .data[["gridded_support"]] == comparison_support,
      .data[["age_window"]] == "common_cohort"
    ) |>
    dplyr::mutate(record_set = "shared_records") |>
    dplyr::select(dplyr::all_of(vec_output_columns))

  data_native_supports <-
    data_support_map |>
    dplyr::filter(.data[["gridded_support"]] %in% native_supports) |>
    dplyr::distinct(
      .data[["human_proxy"]],
      .data[["proxy_support"]],
      .data[["gridded_support"]]
    )

  if (
    anyDuplicated(
      dplyr::select(
        data_native_supports,
        dplyr::all_of(c("human_proxy", "proxy_support"))
      )
    ) > 0L
  ) {
    cli::cli_abort(
      "A proxy support maps to more than one of the native supports."
    )
  }

  data_native_runs <-
    data_runs |>
    dplyr::filter(.data[["age_window"]] == "native") |>
    dplyr::inner_join(
      data_native_supports,
      by = dplyr::join_by("human_proxy", "proxy_support"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(record_set = "all_records") |>
    dplyr::select(dplyr::all_of(vec_output_columns))

  res <-
    dplyr::bind_rows(data_shared_runs, data_native_runs)

  return(res)
}
