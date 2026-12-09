#' @title Build the provenance table of the overlap summary
#' @description
#' List the store fingerprints, bootstrap settings, and shared-unit counts
#' behind the summary of the demography and land-use overlap runs.
#' @param fingerprint_runs
#' Named character vector of overlap run fingerprints.
#' @param fingerprint_single_runs
#' Named character vector of single-proxy run fingerprints.
#' @param fingerprint_inputs
#' Fingerprint of the shared single-proxy inputs (one string).
#' @param config
#' List with `n_bootstrap`, `seed`, and `temporal_block_length`.
#' @param data_shared_units
#' Units shared by the three main proxies with column `analysis`.
#' @return
#' A tibble with columns `item`, `role`, and `value` (all character).
#' @examples
#' \dontrun{
#' build_human_overlap_provenance(
#'   fingerprint_runs = fingerprints,
#'   fingerprint_single_runs = single_fingerprints,
#'   fingerprint_inputs = input_fingerprint,
#'   config = config,
#'   data_shared_units = shared_units
#' )
#' }
build_human_overlap_provenance <- function(
  fingerprint_runs,
  fingerprint_single_runs,
  fingerprint_inputs,
  config,
  data_shared_units
) {
  assertthat::assert_that(
    is.character(fingerprint_runs),
    !is.null(names(fingerprint_runs)),
    is.character(fingerprint_single_runs),
    !is.null(names(fingerprint_single_runs)),
    assertthat::is.string(fingerprint_inputs),
    is.list(config),
    all(c("n_bootstrap", "seed", "temporal_block_length") %in% names(config)),
    is.data.frame(data_shared_units),
    "analysis" %in% names(data_shared_units),
    msg = "Overlap provenance inputs do not satisfy the contract."
  )

  vec_shared_counts <-
    data_shared_units |>
    dplyr::count(.data[["analysis"]]) |>
    tibble::deframe()

  res <-
    tibble::tibble(
      item = c(
        names(fingerprint_runs),
        names(fingerprint_single_runs),
        "inputs", "n_bootstrap", "seed", "temporal_block_length",
        stringr::str_c("n_shared_units_", names(vec_shared_counts))
      ),
      role = c(
        rep("overlap_run", length(fingerprint_runs)),
        rep("single_proxy_run", length(fingerprint_single_runs)),
        "single_proxy_inputs", "setting", "setting", "setting",
        rep("shared_units", length(vec_shared_counts))
      ),
      value = c(
        unname(fingerprint_runs),
        unname(fingerprint_single_runs),
        fingerprint_inputs,
        as.character(config[["n_bootstrap"]]),
        as.character(config[["seed"]]),
        as.character(config[["temporal_block_length"]]),
        as.character(vec_shared_counts)
      )
    )

  return(res)
}
