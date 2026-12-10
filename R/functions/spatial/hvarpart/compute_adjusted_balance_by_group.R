#' @title Compute the dbMEM-adjusted balance overall and per group
#' @description
#' Fit the weighted aggregation model once and return the weighted mean of
#' its predictions with every dbMEM set to zero, over all rows and within
#' each group (continental group).
#' @param mat_design
#' Numeric design matrix of the aggregation model: one indicator column per
#' stratum plus the selected dbMEMs.
#' @param mat_design_adjusted
#' `mat_design` with every dbMEM column set to zero.
#' @param vec_response
#' Numeric response, one value per row of `mat_design`.
#' @param vec_weight
#' Numeric weights, one value per row of `mat_design`.
#' @param vec_group
#' Character vector with the group of each row of `mat_design`.
#' @param group_levels
#' Character vector of the groups to report, in output order. Defaults to
#' the sorted unique values of `vec_group`.
#' @return
#' A named numeric vector: `All` (all rows), then one value per element of
#' `group_levels`. A value is `NA` when the model cannot be fitted or when
#' the group has no row with a finite prediction and a positive weight.
#' @details
#' The fit and the `All` value follow
#' `compute_adjusted_balance_estimate()` step by step (`stats::lm.wfit()`,
#' coefficients of aliased columns set to zero, weighted mean of the finite
#' predictions with a positive weight), so `All` equals its result exactly.
#' A group value is the same weighted mean over the rows of that group.
#' @examples
#' \dontrun{
#' compute_adjusted_balance_by_group(
#'   mat_design = mat_design,
#'   mat_design_adjusted = mat_design_adjusted,
#'   vec_response = vec_response,
#'   vec_weight = vec_weight,
#'   vec_group = vec_group
#' )
#' }
compute_adjusted_balance_by_group <- function(
  mat_design,
  mat_design_adjusted,
  vec_response,
  vec_weight,
  vec_group,
  group_levels = base::sort(base::unique(vec_group))
) {
  assertthat::assert_that(
    is.matrix(mat_design),
    is.numeric(mat_design),
    is.matrix(mat_design_adjusted),
    is.numeric(mat_design_adjusted),
    identical(dim(mat_design), dim(mat_design_adjusted)),
    msg = stringr::str_c(
      "'mat_design' and 'mat_design_adjusted' must be numeric matrices ",
      "of the same dimensions."
    )
  )

  assertthat::assert_that(
    is.numeric(vec_response),
    length(vec_response) == nrow(mat_design),
    is.numeric(vec_weight),
    length(vec_weight) == nrow(mat_design),
    msg = stringr::str_c(
      "'vec_response' and 'vec_weight' must be numeric with one value per ",
      "row of 'mat_design'."
    )
  )

  assertthat::assert_that(
    is.character(vec_group),
    length(vec_group) == nrow(mat_design),
    !anyNA(vec_group),
    msg = stringr::str_c(
      "'vec_group' must be a character vector without NA, with one group ",
      "per row of 'mat_design'."
    )
  )

  assertthat::assert_that(
    is.character(group_levels),
    length(group_levels) > 0L,
    !anyNA(group_levels),
    !anyDuplicated(group_levels),
    msg = "'group_levels' must be a non-empty vector of unique groups."
  )

  vec_names <-
    c("All", group_levels)

  vec_missing <-
    base::rep(
      x = NA_real_,
      times = length(vec_names)
    ) |>
    rlang::set_names(vec_names)

  fit_attempt <-
    purrr::safely(stats::lm.wfit)(
      x = mat_design,
      y = vec_response,
      w = vec_weight
    )

  if (
    !is.null(fit_attempt[["error"]])
  ) {
    return(vec_missing)
  }

  # Aliased columns (for example an empty stratum) have no coefficient and
  #   contribute nothing, as in compute_adjusted_balance_estimate().
  vec_coefficients <-
    fit_attempt[["result"]][["coefficients"]] |>
    tidyr::replace_na(replace = 0)

  vec_predicted <-
    as.numeric(mat_design_adjusted %*% vec_coefficients)

  vec_keep <-
    is.finite(vec_predicted) & is.finite(vec_weight) & vec_weight > 0

  value_all <-
    if (
      !any(vec_keep)
    ) {
      NA_real_
    } else {
      stats::weighted.mean(
        x = vec_predicted[vec_keep],
        w = vec_weight[vec_keep]
      )
    }

  vec_group_values <-
    group_levels |>
    purrr::map_dbl(
      .f = ~ {
        vec_rows <-
          vec_keep & vec_group == .x

        if (
          !any(vec_rows)
        ) {
          NA_real_
        } else {
          stats::weighted.mean(
            x = vec_predicted[vec_rows],
            w = vec_weight[vec_rows]
          )
        }
      }
    )

  res <-
    c(value_all, vec_group_values) |>
    rlang::set_names(vec_names)

  return(res)
}
