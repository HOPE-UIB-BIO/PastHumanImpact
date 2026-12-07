#' @title Fit the H2 HVarPart models of one human-proxy run
#' @description
#' Partition the variation of the m2 matrix of every estimable group between
#' one human predictor and the group's selected climate predictors.
#' @param data_source
#' Data frame with list columns `data_merge`, `m2`, and `climate_predictors`
#' and logical column `is_estimable_design` (a run of
#' `prepare_h2_human_proxy_run()`).
#' @param human_predictor
#' Character scalar, the human predictor column of `data_merge`.
#' @return
#' `data_source` with the list column `varhp` (the `fit_varhp()` result, or
#' `NULL` for groups not fitted) and `fit_error` (the error message of a
#' failed fit, otherwise `NA`).
#' @details
#' Each estimable group is fitted with `fit_varhp()` with the m2 matrix as
#' the response distance, `predictor_vars = list(human = human_predictor,
#' climate = <selected climate predictors>)`, `run_all_predictors = FALSE`,
#' `time_series = FALSE`, and `get_significance = FALSE`, as in the
#' reference H2 analysis. A failed fit does not stop the run.
#' @examples
#' \dontrun{
#' fit_h2_hvarpart_models(data_source = data_run, human_predictor = "kk10")
#' }
fit_h2_hvarpart_models <- function(
  data_source,
  human_predictor
) {
  assertthat::assert_that(
    is.data.frame(data_source),
    all(c("data_merge", "m2", "climate_predictors", "is_estimable_design")
      %in% names(data_source)),
    msg = stringr::str_c(
      "`data_source` must contain `data_merge`, `m2`,",
      "`climate_predictors`, and `is_estimable_design`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    assertthat::is.string(human_predictor),
    !is.na(human_predictor),
    msg = "`human_predictor` must be a character scalar."
  )

  list_fits <-
    purrr::pmap(
      .l = list(
        data_merge = data_source[["data_merge"]],
        mat_m2 = data_source[["m2"]],
        climate_predictors = data_source[["climate_predictors"]],
        is_estimable = data_source[["is_estimable_design"]]
      ),
      .f = ~ {
        data_merge <-
          ..1

        mat_m2 <-
          ..2

        climate_predictors <-
          ..3

        is_estimable <-
          ..4

        if (
          !isTRUE(is_estimable)
        ) {
          return(list(varhp = NULL, fit_error = NA_character_))
        }

        tryCatch(
          list(
            varhp = fit_varhp(
              data_source = data_merge,
              data_response_dist = mat_m2,
              response_vars = NULL,
              response_dist = NULL,
              predictor_vars = list(
                human = human_predictor,
                climate = climate_predictors
              ),
              run_all_predictors = FALSE,
              time_series = FALSE,
              get_significance = FALSE
            ),
            fit_error = NA_character_
          ),
          error = function(err) {
            list(
              varhp = NULL,
              fit_error = stringr::str_c(conditionMessage(err), collapse = " ")
            )
          }
        )
      }
    )

  res <-
    data_source |>
    dplyr::mutate(
      varhp = purrr::map(list_fits, "varhp"),
      fit_error = purrr::map_chr(list_fits, "fit_error")
    )

  return(res)
}
