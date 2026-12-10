#' @title Prepare the status table of spatially controlled overlap models
#' @description
#' Turn the output of `fit_human_overlap_models()` for
#' continental-group-by-age units into a public status table that names
#' the run and records the dbMEM selection of every unit.
#' @param data_fits
#' Output of `fit_human_overlap_models()` with
#' `fit_human_overlap_slice_model()` as fitter; needs the list columns
#' `predictor_vars` and `result`.
#' @param profile_id
#' Profile identifier of the overlap run.
#' @param slice_set
#' Name of the set of continental-group-by-age units.
#' @return
#' `data_fits` without `predictor_vars` and `result`, with `profile_id` as
#' the first column and the added columns `slice_set`,
#' `selection_status_dbmem` (`NA` when the unit has no result), and
#' `selected_dbmem` (selected dbMEM names joined by `";"`, empty when none
#' was selected).
#' @examples
#' \dontrun{
#' prepare_human_overlap_slice_status(
#'   data_fits = output_h1_overlap_fits,
#'   profile_id = "time_slice_spd_kk10_overlap",
#'   slice_set = "common_cohort"
#' )
#' }
prepare_human_overlap_slice_status <- function(
  data_fits,
  profile_id,
  slice_set
) {
  assertthat::assert_that(
    is.data.frame(data_fits),
    all(c("predictor_vars", "result") %in% names(data_fits)),
    is.list(data_fits[["result"]]),
    assertthat::is.string(profile_id),
    assertthat::is.string(slice_set),
    msg = "Overlap slice-status inputs do not satisfy the contract."
  )

  res <-
    data_fits |>
    dplyr::mutate(
      slice_set = .env[["slice_set"]],
      selection_status_dbmem = purrr::map_chr(
        .x = .data[["result"]],
        .f = ~ purrr::pluck(
          .x,
          "selection_status",
          .default = NA_character_
        )
      ),
      selected_dbmem = purrr::map_chr(
        .x = .data[["result"]],
        .f = ~ stringr::str_c(
          purrr::pluck(.x, "selected_dbmem", .default = character()),
          collapse = ";"
        )
      )
    ) |>
    dplyr::select(
      -dplyr::all_of(c("predictor_vars", "result"))
    ) |>
    dplyr::mutate(profile_id = .env[["profile_id"]], .before = 1L)

  return(res)
}
