#' @title Resolve the store of a pipeline profile
#' @description
#' Return the registered store of the contract row that runs a given target
#' script for a given `script_profile`, so a pipeline can import from the
#' upstream store that belongs to the same profile.
#' @param data_contracts
#' Pipeline contract registry with columns `script`, `store_relative_path`,
#' and `script_profile`.
#' @param script
#' Character scalar repository-relative path of the upstream target script,
#' as written in the `script` column.
#' @param script_profile
#' Character scalar profile declared for that script.
#' @return
#' Character scalar store path relative to the project target-data root.
#' @details
#' The function stops with an error unless exactly one contract row matches
#' both the script and the profile.
#' @examples
#' \dontrun{
#' resolve_pipeline_profile_store(
#'   data_contracts = pipeline_contracts,
#'   script = "R/analyses/01_data_preparation/04_pollen/pipeline.R",
#'   script_profile = "target_300_min_150"
#' )
#' }
resolve_pipeline_profile_store <- function(
  data_contracts,
  script,
  script_profile
) {
  assertthat::assert_that(
    is.data.frame(data_contracts),
    all(
      c("script", "store_relative_path", "script_profile") %in%
        names(data_contracts)
    ),
    assertthat::is.string(script),
    !is.na(script),
    assertthat::is.string(script_profile),
    !is.na(script_profile),
    msg = "Pipeline profile-store inputs do not satisfy the contract."
  )

  vec_store <-
    data_contracts |>
    dplyr::filter(
      .data[["script"]] == .env[["script"]],
      as.character(.data[["script_profile"]]) == .env[["script_profile"]]
    ) |>
    dplyr::pull("store_relative_path") |>
    as.character()

  n_matching <-
    length(vec_store)

  if (
    n_matching != 1L
  ) {
    cli::cli_abort(
      c(
        "Profile {.val {script_profile}} of {.file {script}} must match one
          contract row.",
        "x" = "Found {n_matching} contract rows."
      )
    )
  }

  res <-
    vec_store

  return(res)
}
