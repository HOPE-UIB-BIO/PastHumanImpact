#' @title Prepare the observed human-proxy values behind the H2 predictors
#' @description
#' Keep the observed values of the main human proxies from the temporal-model
#' input records, so that H2 windows and constant groups are read from the
#' records that were modelled.
#' @param data_temporal_model
#' Data frame of temporal-model input records with columns `dataset_id`,
#' `region`, `climatezone`, `variable`, `age`, and `value`.
#' @param proxy_predictors
#' Named character vector: names are human-proxy keys, values the matching
#' temporal-model variables.
#' @param support
#' Character scalar, the spatial support of the proxy values.
#' @return
#' A tibble with columns `dataset_id` (character), `region`, `climatezone`,
#' `proxy`, `support`, `age_bp`, and `value_transformed`, one row per record
#' of a human-proxy variable, in input order.
#' @examples
#' \dontrun{
#' prepare_h2_human_proxy_observed(
#'   data_temporal_model = data_temporal_model,
#'   proxy_predictors = c(spd = "sqrt_spd", kk10 = "kk10"),
#'   support = "spd_buffer"
#' )
#' }
prepare_h2_human_proxy_observed <- function(
  data_temporal_model,
  proxy_predictors,
  support
) {
  vec_columns <-
    c("dataset_id", "region", "climatezone", "variable", "age", "value")

  assertthat::assert_that(
    is.data.frame(data_temporal_model),
    all(vec_columns %in% names(data_temporal_model)),
    msg = stringr::str_c(
      "`data_temporal_model` must contain `dataset_id`, `region`,",
      "`climatezone`, `variable`, `age`, and `value`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.character(proxy_predictors),
    length(proxy_predictors) > 0L,
    !anyNA(proxy_predictors),
    !is.null(names(proxy_predictors)),
    all(nzchar(names(proxy_predictors))),
    msg = "`proxy_predictors` must be a named, non-empty character vector."
  )

  assertthat::assert_that(
    assertthat::is.string(support),
    !is.na(support),
    msg = "`support` must be a character scalar."
  )

  data_proxy_keys <-
    tibble::tibble(
      variable = unname(proxy_predictors),
      proxy = names(proxy_predictors)
    )

  res <-
    data_temporal_model |>
    dplyr::filter(.data[["variable"]] %in% proxy_predictors) |>
    dplyr::left_join(
      data_proxy_keys,
      by = dplyr::join_by("variable")
    ) |>
    dplyr::mutate(
      dataset_id = as.character(.data[["dataset_id"]]),
      support = .env[["support"]],
      age_bp = .data[["age"]],
      value_transformed = .data[["value"]]
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "dataset_id", "region", "climatezone", "proxy", "support", "age_bp",
        "value_transformed"
      ))
    ) |>
    tibble::as_tibble()

  return(res)
}
