#' @title Resolve the pollen-count filter of a target store
#' @description
#' Choose the pollen-count filter setting under which a shared target script
#' runs, from the `script_profile` that the pipeline contract registry
#' declares for the active store. Stores without a declared profile, such as
#' the temporary store of `targets::tar_manifest()`, get the canonical
#' setting.
#' @param data_filters
#' Registry returned by `load_pollen_count_filters()`.
#' @param data_contracts
#' Pipeline contract registry with columns `script`, `store_relative_path`,
#' and `script_profile`.
#' @param script
#' Character scalar repository-relative path of the target script.
#' @param store
#' Character scalar path of the active target store, usually
#' `targets::tar_path_store()`.
#' @param data_storage_path
#' Character scalar project data root used to resolve registered stores.
#' @return
#' A named list with one element per registry column (see
#' `resolve_pollen_count_filter()`).
#' @details
#' The profile comes from `resolve_pipeline_profile()` with the canonical
#' filter as default; the function stops with an error if the declared
#' profile is not a registered filter.
#' @examples
#' \dontrun{
#' resolve_store_pollen_count_filter(
#'   data_filters = data_filters,
#'   data_contracts = pipeline_contracts,
#'   script = "R/analyses/01_data_preparation/04_pollen/pipeline.R",
#'   store = targets::tar_path_store(),
#'   data_storage_path = data_storage_path
#' )
#' }
resolve_store_pollen_count_filter <- function(
  data_filters,
  data_contracts,
  script,
  store,
  data_storage_path
) {
  assertthat::assert_that(
    is.data.frame(data_filters),
    all(
      c("pollen_count_filter_id", "filter_role") %in% names(data_filters)
    ),
    msg = "`data_filters` must be the pollen-count filter registry."
  )

  vec_canonical <-
    data_filters |>
    dplyr::filter(.data[["filter_role"]] == "canonical") |>
    dplyr::pull("pollen_count_filter_id")

  assertthat::assert_that(
    length(vec_canonical) == 1L,
    msg = "The pollen-count filter registry needs one canonical filter."
  )

  pollen_count_filter_id <-
    resolve_pipeline_profile(
      data_contracts = data_contracts,
      script = script,
      store = store,
      data_storage_path = data_storage_path,
      default_profile = vec_canonical
    )

  res <-
    resolve_pollen_count_filter(
      data_filters = data_filters,
      key_column = "pollen_count_filter_id",
      key_value = pollen_count_filter_id
    )

  return(res)
}
