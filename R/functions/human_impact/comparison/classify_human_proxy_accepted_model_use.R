#' @title Classify runs by use of an accepted failing predictor model
#' @description
#' Mark, per human-proxy run and group, whether the human predictor or any
#' climate candidate of that group comes from a temporal model whose
#' evaluation failed but which was accepted for prediction.
#' @param data_status
#' Data frame with one row per run and group and columns `human_predictor`,
#' `region`, and `climatezone`.
#' @param data_accepted_models
#' Data frame with one row per accepted model and columns `variable`,
#' `region`, and `climatezone`.
#' @param climate_predictors
#' Character vector of the climate candidate predictors of every run.
#' @return
#' `data_status` with an added logical column `has_accepted_predictor_model`.
#' @details
#' Every climate candidate counts, whether or not the climate selection
#' retained it, so the flag is conservative.
#' @examples
#' \dontrun{
#' classify_human_proxy_accepted_model_use(
#'   data_status = data_status,
#'   data_accepted_models = data_accepted_models,
#'   climate_predictors = "temp_annual"
#' )
#' }
classify_human_proxy_accepted_model_use <- function(
  data_status,
  data_accepted_models,
  climate_predictors
) {
  assertthat::assert_that(
    is.data.frame(data_status),
    all(c("human_predictor", "region", "climatezone") %in%
      names(data_status)),
    msg = stringr::str_c(
      "`data_status` must contain `human_predictor`, `region`, and",
      "`climatezone`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.data.frame(data_accepted_models),
    all(c("variable", "region", "climatezone") %in%
      names(data_accepted_models)),
    msg = stringr::str_c(
      "`data_accepted_models` must contain `variable`, `region`, and",
      "`climatezone`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.character(climate_predictors),
    length(climate_predictors) > 0L,
    !anyNA(climate_predictors),
    msg = "`climate_predictors` must be a non-empty character vector."
  )

  vec_key_accepted <-
    stringr::str_c(
      data_accepted_models[["variable"]],
      data_accepted_models[["region"]],
      data_accepted_models[["climatezone"]],
      sep = "\r"
    )

  vec_has_climate <-
    data_accepted_models |>
    dplyr::filter(.data[["variable"]] %in% climate_predictors) |>
    dplyr::mutate(
      key = stringr::str_c(
        .data[["region"]], .data[["climatezone"]],
        sep = "\r"
      )
    ) |>
    dplyr::pull("key")

  res <-
    data_status |>
    dplyr::mutate(
      has_accepted_predictor_model = stringr::str_c(
        .data[["human_predictor"]], .data[["region"]],
        .data[["climatezone"]],
        sep = "\r"
      ) %in% vec_key_accepted |
        stringr::str_c(
          .data[["region"]], .data[["climatezone"]],
          sep = "\r"
        ) %in% vec_has_climate
    )

  return(res)
}
