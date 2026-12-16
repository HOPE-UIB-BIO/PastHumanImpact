#' @title Summarise the stability flags of the human-proxy outcome cells
#' @description
#' Flag every outcome cell whose class changes under one of the checks: the
#' other response profiles (P), a reported design sensitivity (D), a
#' robustness variant under the headline profile (R), or, for H2, the
#' converged groups only (NC). A cell without any flag is stable.
#' @param data_cells
#' Data frame with one row per outcome cell and the columns `analysis`,
#' `human_proxy`, `age_window`, `outcome_class`, and
#' `class_changes_between_profiles` (logical).
#' @param data_design
#' Optional design-sensitivity acceptance table, with the columns
#' `analysis`, `human_proxy`, `age_window`, `record_set`, `design_variant`,
#' `is_reported`, and `class_changes`. When `NULL` (default), no cell gets
#' the D flag.
#' @param data_robustness
#' Optional robustness comparison table, with the columns `analysis`,
#' `human_proxy`, `age_window`, `is_headline_profile`, and `class_changed`.
#' When `NULL` (default), no cell gets the R flag.
#' @param data_h2_metrics
#' Optional H2 metric table, with the columns `analysis`, `human_proxy`,
#' `age_window`, `profile`, `group_set`, `lwr_95`, and `upr_95`. When `NULL`
#' (default), no cell gets the NC flag.
#' @return
#' `data_cells` with the logical columns `flag_profile`, `flag_design`,
#' `flag_robust`, `flag_converged`, and `is_stable`, and the character column
#' `flag_text` (the letters of the flags, separated by ", ", or `""`).
#' @details
#' A design sensitivity counts only when it is reported, is not the
#' native-window extension, and belongs to the record set of the cell
#' (shared records in the common cohort, all records in the native window).
#' The converged class of an H2 cell is that of the zero-truncated estimate
#' on the converged groups of its group set (`common_groups_converged` in
#' the common cohort, `all_estimable_groups_converged` in the native
#' window), classed with `classify_human_climate_outcome()`.
#' @examples
#' \dontrun{
#' summarise_human_proxy_outcome_flags(
#'   data_cells = data_cells,
#'   data_design = data_design,
#'   data_robustness = data_robustness,
#'   data_h2_metrics = data_h2_metrics
#' )
#' }
summarise_human_proxy_outcome_flags <- function(
  data_cells,
  data_design = NULL,
  data_robustness = NULL,
  data_h2_metrics = NULL
) {
  vec_keys <-
    c("analysis", "human_proxy", "age_window")

  assertthat::assert_that(
    is.data.frame(data_cells),
    all(
      c(vec_keys, "outcome_class", "class_changes_between_profiles") %in%
        names(data_cells)
    ),
    msg = stringr::str_c(
      "'data_cells' needs the columns analysis, human_proxy, age_window, ",
      "outcome_class, and class_changes_between_profiles."
    )
  )

  # A missing check table stands for a check that was not run: no flag.
  if (
    is.null(data_design)
  ) {
    data_design <-
      tibble::tibble(
        analysis = character(),
        human_proxy = character(),
        age_window = character(),
        record_set = character(),
        design_variant = character(),
        is_reported = logical(),
        class_changes = logical()
      )
  }

  if (
    is.null(data_robustness)
  ) {
    data_robustness <-
      tibble::tibble(
        analysis = character(),
        human_proxy = character(),
        age_window = character(),
        is_headline_profile = logical(),
        class_changed = logical()
      )
  }

  assertthat::assert_that(
    is.data.frame(data_design),
    all(
      c(
        vec_keys, "record_set", "design_variant", "is_reported",
        "class_changes"
      ) %in% names(data_design)
    ),
    is.data.frame(data_robustness),
    all(
      c(vec_keys, "is_headline_profile", "class_changed") %in%
        names(data_robustness)
    ),
    msg = "'data_design' or 'data_robustness' lacks required columns."
  )

  data_flag_design <-
    data_design |>
    dplyr::filter(
      .data[["is_reported"]],
      .data[["design_variant"]] != "native_window_extension",
      (.data[["age_window"]] == "common_cohort" &
        .data[["record_set"]] == "shared_records") |
        (.data[["age_window"]] == "native" &
          .data[["record_set"]] == "all_records")
    ) |>
    dplyr::summarise(
      flag_design = any(.data[["class_changes"]]),
      .by = dplyr::all_of(vec_keys)
    )

  data_flag_robust <-
    data_robustness |>
    dplyr::filter(.data[["is_headline_profile"]]) |>
    dplyr::summarise(
      flag_robust = any(.data[["class_changed"]]),
      .by = dplyr::all_of(vec_keys)
    )

  data_converged <-
    if (
      is.null(data_h2_metrics)
    ) {
      tibble::tibble(
        analysis = character(),
        human_proxy = character(),
        age_window = character(),
        converged_class = character()
      )
    } else {
      assertthat::assert_that(
        is.data.frame(data_h2_metrics),
        all(
          c(vec_keys, "profile", "group_set", "lwr_95", "upr_95") %in%
            names(data_h2_metrics)
        ),
        msg = "'data_h2_metrics' lacks required columns."
      )

      data_h2_metrics |>
        dplyr::filter(
          .data[["profile"]] == "zero_truncated",
          (.data[["age_window"]] == "common_cohort" &
            .data[["group_set"]] == "common_groups_converged") |
            (.data[["age_window"]] == "native" &
              .data[["group_set"]] == "all_estimable_groups_converged")
        ) |>
        dplyr::mutate(
          converged_class = classify_human_climate_outcome(
            lwr = .data[["lwr_95"]],
            upr = .data[["upr_95"]]
          )
        ) |>
        dplyr::select(dplyr::all_of(c(vec_keys, "converged_class")))
    }

  res <-
    data_cells |>
    dplyr::left_join(data_flag_design, by = vec_keys) |>
    dplyr::left_join(data_flag_robust, by = vec_keys) |>
    dplyr::left_join(data_converged, by = vec_keys) |>
    dplyr::mutate(
      flag_profile = dplyr::coalesce(
        .data[["class_changes_between_profiles"]],
        FALSE
      ),
      flag_design = dplyr::coalesce(.data[["flag_design"]], FALSE),
      flag_robust = dplyr::coalesce(.data[["flag_robust"]], FALSE),
      flag_converged = dplyr::coalesce(
        .data[["converged_class"]] != .data[["outcome_class"]],
        FALSE
      ),
      flag_text = stringr::str_c(
        dplyr::if_else(.data[["flag_profile"]], " P", ""),
        dplyr::if_else(.data[["flag_design"]], " D", ""),
        dplyr::if_else(.data[["flag_robust"]], " R", ""),
        dplyr::if_else(.data[["flag_converged"]], " NC", "")
      ) |>
        stringr::str_squish() |>
        stringr::str_replace_all(" ", ", "),
      is_stable = .data[["flag_text"]] == ""
    ) |>
    dplyr::select(-dplyr::all_of("converged_class"))

  return(res)
}
