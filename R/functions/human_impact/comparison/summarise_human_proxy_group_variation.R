#' @title Summarise the observed variation of human proxies per group
#' @description
#' Count the observed values of each human proxy within each age window and
#' region-by-climate-zone group, and flag groups in which the observed proxy
#' takes a single value, so it cannot explain any variation in the response.
#' @param data_values
#' Observed human-proxy values with columns `dataset_id`, `proxy`,
#' `support`, `age_bp`, and `value_transformed`.
#' @param data_record_groups
#' Data frame with columns `dataset_id`, `region`, and `climatezone`
#' assigning each record to a group.
#' @param data_windows
#' Data frame with columns `human_proxy`, `window_id`, `age_from`, and
#' `age_to`.
#' @param data_spd_unavailable
#' `NULL` or a data frame with column `dataset_id` listing the records
#' without SPD, which are dropped from the `"spd"` proxy.
#' @param support
#' Character scalar, the support whose values are summarised.
#' @return
#' A tibble with one row per distinct window and group with at least one
#' value, and columns `human_proxy`, `window_id`, `region`, `climatezone`,
#' `n_records`, `n_values`, `n_distinct_values` (integers), and
#' `is_constant` (`TRUE` when the group has at most one distinct value).
#' @details
#' Missing values are ignored. Ages are inclusive at both window limits.
#' Values are compared exactly, so constant groups are those such as HYDE
#' groups that are zero at every record and age of the window.
#' @examples
#' \dontrun{
#' summarise_human_proxy_group_variation(
#'   data_values = data_values,
#'   data_record_groups = data_record_groups,
#'   data_windows = data_windows
#' )
#' }
summarise_human_proxy_group_variation <- function(
  data_values,
  data_record_groups,
  data_windows,
  data_spd_unavailable = NULL,
  support = "spd_buffer"
) {
  assertthat::assert_that(
    is.data.frame(data_values),
    all(c("dataset_id", "proxy", "support", "age_bp", "value_transformed")
      %in% names(data_values)),
    msg = stringr::str_c(
      "`data_values` must contain `dataset_id`, `proxy`, `support`,",
      "`age_bp`, and `value_transformed`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.data.frame(data_record_groups),
    all(c("dataset_id", "region", "climatezone") %in%
      names(data_record_groups)),
    msg = stringr::str_c(
      "`data_record_groups` must contain `dataset_id`, `region`, and",
      "`climatezone`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.data.frame(data_windows),
    all(c("human_proxy", "window_id", "age_from", "age_to") %in%
      names(data_windows)),
    msg = stringr::str_c(
      "`data_windows` must contain `human_proxy`, `window_id`, `age_from`,",
      "and `age_to`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.null(data_spd_unavailable) ||
      (is.data.frame(data_spd_unavailable) &&
        "dataset_id" %in% names(data_spd_unavailable)),
    msg = "`data_spd_unavailable` must be NULL or contain `dataset_id`."
  )

  assertthat::assert_that(
    assertthat::is.string(support),
    msg = "`support` must be a character scalar."
  )

  vec_spd_unavailable <-
    if (
      is.null(data_spd_unavailable)
    ) {
      character(0)
    } else {
      as.character(data_spd_unavailable[["dataset_id"]])
    }

  data_groups <-
    data_record_groups |>
    dplyr::mutate(dataset_id = as.character(.data[["dataset_id"]])) |>
    dplyr::select(dplyr::all_of(c("dataset_id", "region", "climatezone"))) |>
    dplyr::distinct()

  data_observed <-
    data_values |>
    dplyr::filter(
      .data[["support"]] == .env[["support"]],
      !is.na(.data[["value_transformed"]])
    ) |>
    dplyr::mutate(
      dataset_id = as.character(.data[["dataset_id"]]),
      human_proxy = .data[["proxy"]],
      value = .data[["value_transformed"]]
    ) |>
    dplyr::select(
      dplyr::all_of(c("dataset_id", "human_proxy", "age_bp", "value"))
    ) |>
    dplyr::filter(
      !(.data[["human_proxy"]] == "spd" &
        .data[["dataset_id"]] %in% vec_spd_unavailable)
    ) |>
    dplyr::inner_join(
      data_groups,
      by = dplyr::join_by("dataset_id"),
      relationship = "many-to-many"
    )

  res <-
    data_windows |>
    dplyr::distinct(
      dplyr::across(
        dplyr::all_of(c("human_proxy", "window_id", "age_from", "age_to"))
      )
    ) |>
    dplyr::inner_join(
      data_observed,
      by = dplyr::join_by(
        "human_proxy",
        "age_from" <= "age_bp",
        "age_to" >= "age_bp"
      )
    ) |>
    dplyr::summarise(
      n_records = dplyr::n_distinct(.data[["dataset_id"]]),
      n_values = dplyr::n(),
      n_distinct_values = dplyr::n_distinct(.data[["value"]]),
      .by = dplyr::all_of(
        c("human_proxy", "window_id", "region", "climatezone")
      )
    ) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(c("n_records", "n_values", "n_distinct_values")),
        .fns = as.integer
      ),
      is_constant = .data[["n_distinct_values"]] <= 1L
    ) |>
    dplyr::arrange(
      .data[["human_proxy"]], .data[["window_id"]],
      .data[["region"]], .data[["climatezone"]]
    ) |>
    tibble::as_tibble()

  return(res)
}
