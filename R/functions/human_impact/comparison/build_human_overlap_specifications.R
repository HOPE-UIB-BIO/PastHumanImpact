#' @title Build demography and land-use overlap model specifications
#' @description
#' Translate demography and land-use overlap profiles into model
#' specifications that name both proxy columns, the shared age window, and
#' the single-proxy profile of each proxy.
#' @param data_profiles
#' Analysis profiles with columns `profile_id`, `analytical_unit`,
#' `human_proxy`, `proxy_support`, `age_window`, `structural_control`,
#' `enabled`, and `configuration_reference`. Must hold the overlap profiles
#' and the single-proxy profiles of their proxies.
#' @param data_windows
#' Age windows with columns `human_proxy`, `age_window`, `window_id`,
#' `age_min_bp`, and `age_max_bp`, as published by the single-proxy inputs.
#' @param overlap_reference
#' Configuration reference of the overlap profiles.
#' @param single_proxy_reference
#' Configuration reference of the single-proxy profiles.
#' @return
#' A tibble with one row per enabled overlap profile and columns `model_id`
#' (the profile identifier), `analytical_unit`, `human_proxy`,
#' `demography_proxy`, `land_use_proxy`, `proxy_support`, `age_window`,
#' `structural_control`, `demography_column`, `land_use_column`,
#' `window_id`, `age_min_bp`, `age_max_bp`, `demography_profile_id`, and
#' `land_use_profile_id`.
#' @details
#' Supported pairings (`human_proxy` of the overlap profile):
#' `spd_kk10` (square-root SPD with KK10 land use) and
#' `hyde_3_5_population_kk10` (square-root HYDE 3.5 population density with
#' KK10 land use). Proxy columns are named `"<proxy>__<proxy_support>"`, as
#' produced by `prepare_human_proxy_predictor_columns()`. Both proxies must
#' have the same window identifier for the profile's age window. Each proxy
#' must have exactly one enabled single-proxy profile with the same
#' analytical unit, support, window, and structural control. The function
#' stops with an error when a pairing is unsupported or any of these
#' conditions fails.
#' @examples
#' \dontrun{
#' build_human_overlap_specifications(
#'   data_profiles = profiles,
#'   data_windows = windows
#' )
#' }
build_human_overlap_specifications <- function(
  data_profiles,
  data_windows,
  overlap_reference = "human_proxy_h1_overlap",
  single_proxy_reference = "human_proxy_h1"
) {
  vec_profile_columns <-
    c(
      "profile_id", "analytical_unit", "human_proxy", "proxy_support",
      "age_window", "structural_control", "enabled",
      "configuration_reference"
    )

  assertthat::assert_that(
    is.data.frame(data_profiles),
    all(vec_profile_columns %in% names(data_profiles)),
    is.data.frame(data_windows),
    all(c("human_proxy", "age_window", "window_id", "age_min_bp",
      "age_max_bp") %in% names(data_windows)),
    assertthat::is.string(overlap_reference),
    assertthat::is.string(single_proxy_reference),
    msg = "Overlap specification inputs do not satisfy the contract."
  )

  # Each supported pairing names its demography and land-use proxies.
  data_pairings <-
    tibble::tribble(
      ~human_proxy, ~demography_proxy, ~land_use_proxy,
      "spd_kk10", "spd", "kk10",
      "hyde_3_5_population_kk10", "hyde_3_5_population", "kk10"
    )

  data_overlap <-
    data_profiles |>
    dplyr::filter(
      .data[["configuration_reference"]] == overlap_reference,
      .data[["enabled"]] %in% TRUE
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "profile_id", "analytical_unit", "human_proxy", "proxy_support",
        "age_window", "structural_control"
      ))
    )

  vec_unsupported <-
    setdiff(
      dplyr::pull(data_overlap, "human_proxy"),
      dplyr::pull(data_pairings, "human_proxy")
    )

  if (
    length(vec_unsupported) > 0L
  ) {
    cli::cli_abort(
      c(
        "Unsupported demography and land-use pairing.",
        "x" = "Pairings: {.val {vec_unsupported}}."
      )
    )
  }

  data_single <-
    data_profiles |>
    dplyr::filter(
      .data[["configuration_reference"]] == single_proxy_reference,
      .data[["enabled"]] %in% TRUE
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "profile_id", "analytical_unit", "human_proxy", "proxy_support",
        "age_window", "structural_control"
      ))
    )

  data_windows_proxy <-
    data_windows |>
    dplyr::select(
      dplyr::all_of(c(
        "human_proxy", "age_window", "window_id", "age_min_bp", "age_max_bp"
      ))
    )

  data_specs <-
    data_overlap |>
    dplyr::left_join(
      data_pairings,
      by = dplyr::join_by("human_proxy"),
      relationship = "many-to-one"
    ) |>
    dplyr::left_join(
      data_windows_proxy |>
        dplyr::rename(
          demography_proxy = "human_proxy",
          demography_window_id = "window_id"
        ),
      by = dplyr::join_by("demography_proxy", "age_window"),
      relationship = "many-to-one"
    ) |>
    dplyr::left_join(
      data_windows_proxy |>
        dplyr::select(
          dplyr::all_of(c("human_proxy", "age_window", "window_id"))
        ) |>
        dplyr::rename(
          land_use_proxy = "human_proxy",
          land_use_window_id = "window_id"
        ),
      by = dplyr::join_by("land_use_proxy", "age_window"),
      relationship = "many-to-one"
    )

  vec_without_window <-
    data_specs |>
    dplyr::filter(
      is.na(.data[["demography_window_id"]]) |
        is.na(.data[["land_use_window_id"]]) |
        .data[["demography_window_id"]] != .data[["land_use_window_id"]]
    ) |>
    dplyr::pull("profile_id")

  if (
    length(vec_without_window) > 0L
  ) {
    cli::cli_abort(
      c(
        "The two proxies of an overlap profile need one shared window.",
        "x" = "Profiles: {.val {vec_without_window}}."
      )
    )
  }

  data_specs_single <-
    data_specs |>
    dplyr::left_join(
      data_single |>
        dplyr::rename(
          demography_proxy = "human_proxy",
          demography_profile_id = "profile_id"
        ),
      by = dplyr::join_by(
        "demography_proxy", "analytical_unit", "proxy_support", "age_window",
        "structural_control"
      ),
      relationship = "many-to-many"
    ) |>
    dplyr::left_join(
      data_single |>
        dplyr::rename(
          land_use_proxy = "human_proxy",
          land_use_profile_id = "profile_id"
        ),
      by = dplyr::join_by(
        "land_use_proxy", "analytical_unit", "proxy_support", "age_window",
        "structural_control"
      ),
      relationship = "many-to-many"
    )

  vec_unmatched <-
    data_specs_single |>
    dplyr::mutate(
      is_unmatched = is.na(.data[["demography_profile_id"]]) |
        is.na(.data[["land_use_profile_id"]])
    ) |>
    dplyr::summarise(
      is_invalid = any(.data[["is_unmatched"]]) || dplyr::n() != 1L,
      .by = "profile_id"
    ) |>
    dplyr::filter(.data[["is_invalid"]]) |>
    dplyr::pull("profile_id")

  if (
    length(vec_unmatched) > 0L
  ) {
    cli::cli_abort(
      c(
        "Each proxy needs exactly one matching single-proxy profile.",
        "x" = "Overlap profiles: {.val {vec_unmatched}}."
      )
    )
  }

  res <-
    data_specs_single |>
    dplyr::mutate(
      model_id = .data[["profile_id"]],
      demography_column = stringr::str_c(
        .data[["demography_proxy"]], .data[["proxy_support"]],
        sep = "__"
      ),
      land_use_column = stringr::str_c(
        .data[["land_use_proxy"]], .data[["proxy_support"]],
        sep = "__"
      ),
      window_id = .data[["demography_window_id"]]
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "model_id", "analytical_unit", "human_proxy", "demography_proxy",
        "land_use_proxy", "proxy_support", "age_window",
        "structural_control", "demography_column", "land_use_column",
        "window_id", "age_min_bp", "age_max_bp", "demography_profile_id",
        "land_use_profile_id"
      ))
    )

  return(res)
}
