#' @title Build the result of one spatially controlled overlap model
#' @description
#' Assemble the list returned by `fit_human_overlap_slice_model()` for one
#' continental-group-by-age unit, whether or not the model was fitted.
#' @param status
#' Fit status of the unit.
#' @param n_samples
#' Number of records used or available.
#' @param design_rank
#' Rank of the intercept and focal predictors, or `NA`.
#' @param selection_status
#' Status of the dbMEM selection, or `NA`.
#' @param selected_dbmem
#' Character vector of selected dbMEM names.
#' @param fit_overlap
#' Output of `fit_human_overlap_hvarpart()`, or `NULL` when not fitted.
#' @return
#' A list with `status`, `n_samples`, `design_rank`, `selection_status`,
#' `n_selected_dbmem`, `selected_dbmem`, `overlap_hvarpart` (`NULL` when not
#' fitted), and `total_adjusted_r_squared` (`NA` when not fitted).
#' @examples
#' \dontrun{
#' build_human_overlap_slice_result(
#'   status = "missing_predictor_group",
#'   n_samples = 40L
#' )
#' }
build_human_overlap_slice_result <- function(
  status,
  n_samples,
  design_rank = NA_integer_,
  selection_status = NA_character_,
  selected_dbmem = character(),
  fit_overlap = NULL
) {
  assertthat::assert_that(
    assertthat::is.string(status),
    is.numeric(n_samples),
    length(n_samples) == 1L,
    length(design_rank) == 1L,
    length(selection_status) == 1L,
    is.character(selected_dbmem),
    is.null(fit_overlap) || is.list(fit_overlap),
    msg = "Overlap slice result inputs do not satisfy the contract."
  )

  total_adjusted_r_squared <-
    if (
      is.null(fit_overlap)
    ) {
      NA_real_
    } else {
      fit_overlap[["total_adjusted_r_squared"]]
    }

  res <-
    list(
      status = status,
      n_samples = as.integer(n_samples),
      design_rank = as.integer(design_rank),
      selection_status = as.character(selection_status),
      n_selected_dbmem = length(selected_dbmem),
      selected_dbmem = selected_dbmem,
      overlap_hvarpart = fit_overlap[["overlap_hvarpart"]],
      total_adjusted_r_squared = total_adjusted_r_squared
    )

  return(res)
}
