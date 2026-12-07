#' @title Build a brms formula from configured formula text
#' @description
#' Convert the `formula_text` of a temporal-model configuration into a
#' `brms` formula, including any distributional parts.
#' @param formula_text
#' Character scalar with one or more formulas separated by `"; "`. The first
#' formula is the model of the mean; each further formula models a
#' distributional parameter (for example `zi` or `hu`).
#' @return
#' A `brmsformula` object.
#' @details
#' The text is split on semicolons and each part is parsed with
#' `stats::as.formula()`.
#' @examples
#' \dontrun{
#' build_brms_model_formula(
#'   formula_text =
#'     "value ~ s(age, k = 8, bs = 'cr'); zi ~ s(age, k = 8, bs = 'cr')"
#' )
#' }
build_brms_model_formula <- function(formula_text) {
  assertthat::assert_that(
    is.character(formula_text),
    length(formula_text) == 1L,
    !is.na(formula_text),
    nzchar(formula_text),
    msg = "`formula_text` must be a single non-empty character value."
  )

  list_formulas <-
    formula_text |>
    stringr::str_split_1(pattern = ";") |>
    stringr::str_trim() |>
    purrr::map(
      .f = ~ stats::as.formula(.x, env = globalenv())
    )

  res <-
    rlang::exec(
      brms::bf,
      !!!list_formulas
    )

  return(res)
}
