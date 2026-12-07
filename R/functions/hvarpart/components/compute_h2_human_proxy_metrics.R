#' @title Compute the H2 decision metric for every profile and group set
#' @description
#' Compute the human-minus-climate allocation with its stratified bootstrap
#' interval for every combination of H2 human-proxy profile and group set.
#' @param data_status
#' Data frame with one row per run and group, as returned by
#' `summarise_h2_human_proxy_status()`.
#' @param data_common_groups
#' Data frame of the common groups, as returned by
#' `select_human_proxy_common_groups()`.
#' @param data_importance
#' Data frame of HVarPart contributions with columns `profile_id`, `region`,
#' `climatezone`, `predictor`, and `individual`.
#' @param profile_ids
#' Non-empty character vector of profile IDs.
#' @param group_sets
#' Non-empty character vector of group sets accepted by
#' `filter_human_proxy_group_set()`.
#' @param n_bootstrap
#' Integer number of bootstrap replicates.
#' @param seed
#' Integer seed of the bootstrap.
#' @return
#' A tibble with columns `profile_id`, `group_set`, and `result` (the list
#' returned by `summarise_h2_human_proxy_decision_metric()`), one row per
#' profile and group set, profiles in the given order and group sets within
#' them.
#' @examples
#' \dontrun{
#' compute_h2_human_proxy_metrics(
#'   data_status = table_h2_proxy_status,
#'   data_common_groups = table_h2_proxy_common_groups,
#'   data_importance = data_h2_proxy_importance,
#'   profile_ids = data_h2_proxy_profiles[["profile_id"]],
#'   group_sets = c("common_groups", "all_estimable_groups"),
#'   n_bootstrap = 1999L,
#'   seed = 1234L
#' )
#' }
compute_h2_human_proxy_metrics <- function(
  data_status,
  data_common_groups,
  data_importance,
  profile_ids,
  group_sets,
  n_bootstrap,
  seed
) {
  vec_group_keys <-
    c("profile_id", "region", "climatezone")

  assertthat::assert_that(
    is.data.frame(data_importance),
    all(c(vec_group_keys, "predictor", "individual") %in%
      names(data_importance)),
    msg = stringr::str_c(
      "`data_importance` must contain `profile_id`, `region`,",
      "`climatezone`, `predictor`, and `individual`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.character(profile_ids),
    length(profile_ids) > 0L,
    !anyNA(profile_ids),
    msg = "`profile_ids` must be a non-empty character vector."
  )

  assertthat::assert_that(
    is.character(group_sets),
    length(group_sets) > 0L,
    !anyNA(group_sets),
    msg = "`group_sets` must be a non-empty character vector."
  )

  res <-
    tidyr::expand_grid(
      profile_id = profile_ids,
      group_set = group_sets
    ) |>
    dplyr::mutate(
      result = purrr::map2(
        .x = .data[["profile_id"]],
        .y = .data[["group_set"]],
        .f = ~ {
          data_status_profile <-
            filter_human_proxy_group_set(
              data_status = data_status,
              data_common_groups = data_common_groups,
              group_set = .y
            ) |>
            dplyr::filter(.data[["profile_id"]] == .x)

          data_importance_profile <-
            data_importance |>
            dplyr::semi_join(
              data_status_profile,
              by = dplyr::join_by("profile_id", "region", "climatezone")
            ) |>
            dplyr::select(
              dplyr::all_of(c(
                "region", "climatezone", "predictor", "individual"
              ))
            )

          summarise_h2_human_proxy_decision_metric(
            data_importance = data_importance_profile,
            n_bootstrap = n_bootstrap,
            seed = seed
          )
        }
      )
    )

  return(res)
}
