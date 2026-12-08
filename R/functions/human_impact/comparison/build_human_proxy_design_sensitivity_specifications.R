#' @title Build run specifications of the single-proxy design sensitivities
#' @description
#' Translate each design-sensitivity profile into the run specification of
#' its reference single-proxy run, with the design variant and the unit sets
#' that hold the variant's transformed inputs.
#' @param data_profiles
#' Data frame of design-sensitivity profiles with `profile_id`,
#' `analytical_unit`, `human_proxy`, `human_predictor_specification`,
#' `proxy_support`, and `age_window`. The predictor specification is
#' `<reference specification>__<design variant>`.
#' @param data_reference_specifications
#' Run specifications of the reference runs, with `model_id`,
#' `model_label`, `human_candidates`, `human_preference`, `exploratory`,
#' `analytical_unit`, `human_proxy`, `proxy_support`, `age_window`,
#' `window_id`, `age_min_bp`, and `age_max_bp`.
#' @param design_variants
#' Character vector of supported design variants.
#' @param slice_sets
#' Named character vector of the reference region-by-age unit sets, with
#' names `common_cohort` and `native`.
#' @return
#' Tibble with one row per profile: the reference specification columns,
#' with `model_id` set to the profile and `model_label` extended by the
#' variant, plus `reference_model_id`, `design_variant`,
#' `reference_window_id`, `window_id` (`<variant>__<reference window>`),
#' `reference_slice_set`, and `slice_set` (`<variant>__<reference set>`).
#' @details
#' A profile must match exactly one reference specification on
#' `analytical_unit`, `human_proxy`, `proxy_support`, and `age_window`. An
#' unknown variant, a specification without the `__` separator, or a missing
#' or ambiguous reference is an error.
#' @examples
#' \dontrun{
#' build_human_proxy_design_sensitivity_specifications(
#'   profiles, reference_specs, "proxy_rank_within_unit",
#'   c(common_cohort = "common_cohort_2000_8000",
#'     native = "all_records_500_11500")
#' )
#' }
build_human_proxy_design_sensitivity_specifications <- function(
  data_profiles,
  data_reference_specifications,
  design_variants,
  slice_sets
) {
  vec_profile_columns <-
    c(
      "profile_id", "analytical_unit", "human_proxy",
      "human_predictor_specification", "proxy_support", "age_window"
    )

  vec_reference_columns <-
    c(
      "model_id", "model_label", "human_candidates", "human_preference",
      "exploratory", "analytical_unit", "human_proxy", "proxy_support",
      "age_window", "window_id", "age_min_bp", "age_max_bp"
    )

  vec_key_columns <-
    c("analytical_unit", "human_proxy", "proxy_support", "age_window")

  assertthat::assert_that(
    is.data.frame(data_profiles),
    all(vec_profile_columns %in% names(data_profiles)),
    !anyDuplicated(data_profiles[["profile_id"]]),
    is.data.frame(data_reference_specifications),
    all(vec_reference_columns %in% names(data_reference_specifications)),
    is.character(design_variants),
    length(design_variants) > 0L,
    is.character(slice_sets),
    setequal(names(slice_sets), c("common_cohort", "native")),
    msg = "Design-sensitivity specification inputs do not satisfy the contract."
  )

  data_variants <-
    data_profiles |>
    dplyr::select(dplyr::all_of(vec_profile_columns)) |>
    dplyr::mutate(
      design_variant = stringr::str_extract(
        .data[["human_predictor_specification"]],
        "(?<=__)[a-z0-9_]+$"
      )
    )

  vec_unknown <-
    data_variants |>
    dplyr::filter(
      is.na(.data[["design_variant"]]) |
        !.data[["design_variant"]] %in% design_variants
    ) |>
    dplyr::pull("profile_id")

  if (
    length(vec_unknown) > 0L
  ) {
    cli::cli_abort(
      c(
        "Unknown or missing design variant in a profile.",
        "i" = "Profiles: {.val {vec_unknown}}."
      )
    )
  }

  data_matches <-
    data_variants |>
    dplyr::left_join(
      data_reference_specifications |>
        dplyr::select(dplyr::all_of(vec_reference_columns)),
      by = vec_key_columns,
      relationship = "many-to-many"
    )

  data_match_counts <-
    data_matches |>
    dplyr::summarise(
      n_matches = sum(!is.na(.data[["model_id"]])),
      .by = "profile_id"
    )

  vec_unmatched <-
    data_match_counts |>
    dplyr::filter(.data[["n_matches"]] != 1L) |>
    dplyr::pull("profile_id")

  if (
    length(vec_unmatched) > 0L
  ) {
    cli::cli_abort(
      c(
        "Every profile needs exactly one reference specification.",
        "i" = "Profiles: {.val {vec_unmatched}}."
      )
    )
  }

  res <-
    data_matches |>
    dplyr::mutate(
      reference_model_id = .data[["model_id"]],
      model_id = .data[["profile_id"]],
      model_label = stringr::str_c(
        .data[["model_label"]], " [", .data[["design_variant"]], "]"
      ),
      reference_window_id = .data[["window_id"]],
      window_id = stringr::str_c(
        .data[["design_variant"]], "__", .data[["window_id"]]
      ),
      reference_slice_set = unname(slice_sets[.data[["age_window"]]]),
      slice_set = stringr::str_c(
        .data[["design_variant"]], "__", .data[["reference_slice_set"]]
      )
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "model_id", "model_label", "human_candidates", "human_preference",
        "exploratory", "analytical_unit", "human_proxy", "proxy_support",
        "age_window", "window_id", "age_min_bp", "age_max_bp",
        "reference_model_id", "design_variant", "reference_window_id",
        "reference_slice_set", "slice_set"
      ))
    )

  return(res)
}
