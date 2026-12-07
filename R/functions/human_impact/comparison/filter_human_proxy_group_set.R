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
#' filter_human_proxy_group_set(
#'   data_status = data_status,
#'   data_common_groups = data_common_groups,
#'   group_set = "common_groups"
#' )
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
    msg = stringr::str_c(
      "`group_set` must be one of: ",
      stringr::str_c(vec_group_sets, collapse = ", ")
    )
  )

  assertthat::assert_that(
    is.data.frame(data_status),
    all(c("age_window", "profile_id", "region", "climatezone",
      "is_estimable", "has_accepted_predictor_model") %in%
      names(data_status)),
    msg = stringr::str_c(
      "`data_status` must contain `age_window`, `profile_id`, `region`,",
      "`climatezone`, `is_estimable`, and `has_accepted_predictor_model`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.data.frame(data_common_groups),
    all(c("age_window", "region", "climatezone") %in%
      names(data_common_groups)),
    msg = stringr::str_c(
      "`data_common_groups` must contain `age_window`, `region`, and",
      "`climatezone`.",
      sep = " "
    )
  )

  vec_group_keys <-
    c("age_window", "region", "climatezone")

  is_common_set <-
    group_set %in% c("common_groups", "common_groups_converged")

  data_common_keys <-
    data_common_groups |>
    dplyr::distinct(dplyr::across(dplyr::all_of(vec_group_keys))) |>
    dplyr::mutate(is_common_group = TRUE)

  data_flagged_keys <-
    data_status |>
    dplyr::filter(.data[["has_accepted_predictor_model"]]) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(vec_group_keys))) |>
    dplyr::mutate(is_flagged_group = TRUE)

  res <-
    data_status |>
    dplyr::filter(.data[["is_estimable"]]) |>
    dplyr::left_join(
      data_common_keys,
      by = dplyr::join_by(!!!rlang::syms(vec_group_keys))
    ) |>
    dplyr::left_join(
      data_flagged_keys,
      by = dplyr::join_by(!!!rlang::syms(vec_group_keys))
    ) |>
    dplyr::mutate(
      dplyr::across(
        .cols = dplyr::all_of(c("is_common_group", "is_flagged_group")),
        .fns = ~ dplyr::coalesce(.x, FALSE)
      )
    ) |>
    dplyr::filter(
      !is_common_set | .data[["is_common_group"]],
      group_set != "common_groups_converged" | !.data[["is_flagged_group"]],
      group_set != "all_estimable_groups_converged" |
        !.data[["has_accepted_predictor_model"]]
    ) |>
    dplyr::select(-dplyr::all_of(c("is_common_group", "is_flagged_group"))) |>
    tibble::as_tibble()

  return(res)
}
