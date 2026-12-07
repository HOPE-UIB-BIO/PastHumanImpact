#' @title Resolve the temporal configuration reference
#' @description
#' Set the declared model-policy hash while preserving an existing non-missing
#' reference unless replacement is explicitly requested.
#' @param data_config Temporal-model configuration.
#' @param reference_hash Character scalar policy hash.
#' @param overwrite Logical scalar controlling replacement.
#' @return Configuration tibble with configuration_reference_hash.
#' @examples
#' resolve_temporal_configuration_reference(
#'   data_config = tibble::tibble(model_id = "a"),
#'   reference_hash = "policy"
#' )
resolve_temporal_configuration_reference <- function(
  data_config,
  reference_hash,
  overwrite = FALSE
) {
  assertthat::assert_that(
    is.data.frame(data_config),
    is.character(reference_hash),
    length(reference_hash) == 1L,
    !is.na(reference_hash),
    nzchar(reference_hash),
    is.logical(overwrite),
    length(overwrite) == 1L,
    !is.na(overwrite),
    msg = "Temporal configuration reference inputs are invalid."
  )

  vec_current_reference <-
    if ("configuration_reference_hash" %in% names(data_config)) {
      as.character(data_config[["configuration_reference_hash"]])
    } else {
      rep(x = NA_character_, times = nrow(data_config))
    }

  vec_is_missing <-
    is.na(vec_current_reference) |
    !nzchar(vec_current_reference)

  vec_reference <-
    if (isTRUE(overwrite)) {
      rep(x = reference_hash, times = nrow(data_config))
    } else {
      dplyr::if_else(
        condition = vec_is_missing,
        true = reference_hash,
        false = vec_current_reference
      )
    }

  res <-
    data_config |>
    dplyr::mutate(
      configuration_reference_hash = vec_reference
    )

  return(res)
}
