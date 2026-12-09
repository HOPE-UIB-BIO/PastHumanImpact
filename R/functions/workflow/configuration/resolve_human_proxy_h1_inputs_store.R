#' @title Resolve the inputs store of a single-proxy H1 profile
#' @description
#' Find the shared-inputs store that a single-proxy H1 run must read: the
#' profile's configuration reference names its pollen-count filter, and the
#' pipeline contract registry names the inputs store built under that filter.
#' @param profile_id
#' Character scalar single-proxy H1 profile identifier.
#' @param data_profiles
#' Analysis profiles with columns `profile_id` and
#' `configuration_reference`.
#' @param data_filters
#' Registry returned by `load_pollen_count_filters()`.
#' @param data_contracts
#' Pipeline contract registry with columns `script`, `store_relative_path`,
#' and `script_profile`.
#' @param script_inputs
#' Character scalar repository-relative path of the inputs target script.
#' @return
#' Character scalar store path relative to the project target-data root.
#' @details
#' The function stops with an error when the profile is unknown or
#' duplicated, its configuration reference belongs to no pollen-count filter,
#' or the contract registry has no unique inputs store for that filter.
#' @examples
#' \dontrun{
#' resolve_human_proxy_h1_inputs_store(
#'   profile_id = "within_dataset_spd_spd_buffer_common_cohort_time_control",
#'   data_profiles = data_profiles,
#'   data_filters = data_filters,
#'   data_contracts = pipeline_contracts,
#'   script_inputs = "R/analyses/.../human_proxies/01_inputs/pipeline.R"
#' )
#' }
resolve_human_proxy_h1_inputs_store <- function(
  profile_id,
  data_profiles,
  data_filters,
  data_contracts,
  script_inputs
) {
  assertthat::assert_that(
    assertthat::is.string(profile_id),
    !is.na(profile_id),
    is.data.frame(data_profiles),
    all(c("profile_id", "configuration_reference") %in% names(data_profiles)),
    is.data.frame(data_filters),
    assertthat::is.string(script_inputs),
    msg = "H1 inputs-store lookup inputs do not satisfy the contract."
  )

  vec_reference <-
    data_profiles |>
    dplyr::filter(.data[["profile_id"]] == .env[["profile_id"]]) |>
    dplyr::pull("configuration_reference") |>
    as.character()

  if (
    length(vec_reference) != 1L
  ) {
    cli::cli_abort(
      c(
        "Profile {.val {profile_id}} must occur once in the analysis profiles.",
        "x" = "Found {length(vec_reference)} rows."
      )
    )
  }

  pollen_count_filter <-
    resolve_pollen_count_filter(
      data_filters = data_filters,
      key_column = "h1_configuration_reference",
      key_value = vec_reference
    )

  res <-
    resolve_pipeline_profile_store(
      data_contracts = data_contracts,
      script = script_inputs,
      script_profile = pollen_count_filter[["pollen_count_filter_id"]]
    )

  return(res)
}
