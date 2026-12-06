#' @title Select the estimable groups of one H2 human-proxy group set
#' @description
#' Return the estimable run-by-group rows that enter the decision metric of
#' one group set: all estimable groups of each run, or the groups common to
#' every run of a window, each optionally restricted to groups whose
#' predictor models all passed evaluation.
#' @param data_status
#' Data frame with one row per run and group and columns `age_window`,
#' `profile_id`, `region`, `climatezone`, and logical `is_estimable` and
#' `has_accepted_predictor_model`.
#' @param data_common_groups
#' Data frame of the common groups with columns `age_window`, `region`, and
#' `climatezone`, as returned by `select_human_proxy_common_groups()`.
#' @param group_set
#' Character scalar, one of `"common_groups"`, `"all_estimable_groups"`,
#' `"common_groups_converged"`, or `"all_estimable_groups_converged"`.
#' @return
#' The estimable rows of `data_status` in the group set, as a tibble.
#' @details
#' `"common_groups_converged"` drops a group from every run of the window when
#' any run of that window uses an accepted failing predictor model there, so
#' the proxies are still compared on identical groups.
#' `"all_estimable_groups_converged"` drops only the run's own flagged groups.
#' @examples
#' \dontrun{
#' filter_human_proxy_group_set(status, common_groups, "common_groups")
#' }
filter_human_proxy_group_set <- function(
  data_status,
  data_common_groups,
  group_set
) {
  vec_group_sets <-
    c(
      "common_groups", "all_estimable_groups",
      "common_groups_converged", "all_estimable_groups_converged"
    )

  assertthat::assert_that(
    assertthat::is.string(group_set),
    group_set %in% vec_group_sets,
    msg = paste(
      "`group_set` must be one of:",
      paste(vec_group_sets, collapse = ", ")
    )
  )

  assertthat::assert_that(
    is.data.frame(data_status),
    all(c("age_window", "profile_id", "region", "climatezone",
      "is_estimable", "has_accepted_predictor_model") %in%
      names(data_status)),
    msg = paste(
      "`data_status` must contain `age_window`, `profile_id`, `region`,",
      "`climatezone`, `is_estimable`, and `has_accepted_predictor_model`."
    )
  )

  assertthat::assert_that(
    is.data.frame(data_common_groups),
    all(c("age_window", "region", "climatezone") %in%
      names(data_common_groups)),
    msg = paste(
      "`data_common_groups` must contain `age_window`, `region`, and",
      "`climatezone`."
    )
  )

  vec_group_keys <-
    c("age_window", "region", "climatezone")

  res <-
    data_status |>
    dplyr::filter(.data[["is_estimable"]])

  if (
    group_set %in% c("common_groups", "common_groups_converged")
  ) {
    res <-
      res |>
      dplyr::semi_join(
        data_common_groups,
        by = dplyr::join_by(!!!rlang::syms(vec_group_keys))
      )
  }

  if (
    identical(group_set, "common_groups_converged")
  ) {
    res <-
      res |>
      dplyr::anti_join(
        data_status |>
          dplyr::filter(.data[["has_accepted_predictor_model"]]) |>
          dplyr::distinct(dplyr::across(dplyr::all_of(vec_group_keys))),
        by = dplyr::join_by(!!!rlang::syms(vec_group_keys))
      )
  }

  if (
    identical(group_set, "all_estimable_groups_converged")
  ) {
    res <-
      res |>
      dplyr::filter(!.data[["has_accepted_predictor_model"]])
  }

  res <-
    tibble::as_tibble(res)

  return(res)
}
