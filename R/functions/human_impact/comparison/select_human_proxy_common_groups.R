#' @title Select the groups estimable in every human-proxy run
#' @description
#' Keep, within each age window, the region-by-climate-zone groups that are
#' estimable in every human-proxy run of that window, so the runs compare
#' the proxies on identical groups.
#' @param data_status
#' Data frame with one row per run and group and columns `age_window`,
#' `profile_id`, `region`, `climatezone`, and logical `is_estimable`.
#' @return
#' A tibble with columns `age_window`, `region`, `climatezone`, and `n_runs`
#' (integer number of runs of the window), one row per common group, sorted
#' by window and group.
#' @details
#' A group missing from a run counts as not estimable in that run.
#' @examples
#' \dontrun{
#' select_human_proxy_common_groups(data_status = data_status)
#' }
select_human_proxy_common_groups <- function(data_status) {
  assertthat::assert_that(
    is.data.frame(data_status),
    all(c("age_window", "profile_id", "region", "climatezone",
      "is_estimable") %in% names(data_status)),
    msg = stringr::str_c(
      "`data_status` must contain `age_window`, `profile_id`, `region`,",
      "`climatezone`, and `is_estimable`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.logical(data_status[["is_estimable"]]),
    !anyNA(data_status[["is_estimable"]]),
    msg = "`is_estimable` must be TRUE or FALSE."
  )

  data_runs <-
    data_status |>
    dplyr::summarise(
      n_runs = dplyr::n_distinct(.data[["profile_id"]]),
      .by = "age_window"
    )

  res <-
    data_status |>
    dplyr::filter(.data[["is_estimable"]]) |>
    dplyr::summarise(
      n_estimable = dplyr::n_distinct(.data[["profile_id"]]),
      .by = c("age_window", "region", "climatezone")
    ) |>
    dplyr::inner_join(data_runs, by = dplyr::join_by("age_window")) |>
    dplyr::filter(.data[["n_estimable"]] == .data[["n_runs"]]) |>
    dplyr::mutate(n_runs = as.integer(.data[["n_runs"]])) |>
    dplyr::select(
      dplyr::all_of(c("age_window", "region", "climatezone", "n_runs"))
    ) |>
    dplyr::arrange(
      .data[["age_window"]], .data[["region"]], .data[["climatezone"]]
    ) |>
    tibble::as_tibble()

  return(res)
}
