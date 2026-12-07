#' @title Prepare human-proxy values for the temporal predictor models
#' @description
#' Select the human-proxy values of the human-proxy data layer that the
#' temporal predictor models use, one model variable per proxy, at one
#' spatial support.
#' @param data_values
#' Data frame from `data_human_proxy_values` with columns `dataset_id`,
#' `age_bp`, `proxy`, `support`, `value`, and `value_transformed`.
#' @param data_spd_unavailable
#' Optional data frame with a `dataset_id` column listing records without
#' SPD at any radius. Their SPD values are fill values and are dropped.
#' @param proxy_variables
#' Named character vector: names are the model variable names and values
#' the proxies of `data_values`.
#' @param support
#' Character scalar spatial support to use.
#' @param fraction_variables
#' Character vector of model variables that are land-use fractions. Their
#' values must lie in \[0, 1), because they are modelled with a
#' zero-inflated beta distribution, which has no mass at 1.
#' @return
#' A tibble with columns `dataset_id` (character), `age`, `variable`, and
#' `value` (the transformed value), without missing values.
#' @details
#' `value_transformed` is used, so SPD enters as its square root and the
#' land-use fractions untransformed, as defined by the data layer. Records
#' listed in `data_spd_unavailable` are dropped only for the variable of
#' proxy `"spd"`. The function stops when a fraction variable has a value
#' outside \[0, 1).
#' @examples
#' \dontrun{
#' prepare_human_proxy_temporal_model_input(data_values = data_values)
#' }
prepare_human_proxy_temporal_model_input <- function(
  data_values,
  data_spd_unavailable = NULL,
  proxy_variables = c(
    sqrt_spd = "spd",
    kk10 = "kk10",
    hyde_3_5_land_use = "hyde_3_5_land_use"
  ),
  support = "spd_buffer",
  fraction_variables = c("kk10", "hyde_3_5_land_use")
) {
  vec_value_columns <-
    c("dataset_id", "age_bp", "proxy", "support", "value_transformed")

  assertthat::assert_that(
    is.data.frame(data_values),
    all(vec_value_columns %in% names(data_values)),
    msg = stringr::str_c(
      "`data_values` must be a data frame with `dataset_id`, `age_bp`,",
      "`proxy`, `support`, and `value_transformed`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.character(proxy_variables),
    length(proxy_variables) > 0L,
    !is.null(names(proxy_variables)),
    all(nzchar(names(proxy_variables))),
    !anyDuplicated(names(proxy_variables)),
    !anyDuplicated(proxy_variables),
    msg = "`proxy_variables` must be a uniquely named character vector."
  )

  assertthat::assert_that(
    is.null(data_spd_unavailable) ||
      (is.data.frame(data_spd_unavailable) &&
        "dataset_id" %in% names(data_spd_unavailable)),
    msg = "`data_spd_unavailable` must be NULL or have a `dataset_id` column."
  )

  assertthat::assert_that(
    is.character(support),
    length(support) == 1L,
    msg = "`support` must be a character scalar."
  )

  assertthat::assert_that(
    is.character(fraction_variables),
    !anyNA(fraction_variables),
    msg = "`fraction_variables` must be a character vector without NA."
  )

  vec_spd_unavailable <-
    if (
      is.null(data_spd_unavailable)
    ) {
      character(0)
    } else {
      data_spd_unavailable |>
        dplyr::pull("dataset_id") |>
        as.character()
    }

  data_variables <-
    tibble::tibble(
      variable = names(proxy_variables),
      proxy = unname(proxy_variables)
    )

  res <-
    data_values |>
    dplyr::mutate(dataset_id = as.character(.data[["dataset_id"]])) |>
    dplyr::filter(.data[["support"]] == .env[["support"]]) |>
    dplyr::inner_join(
      data_variables,
      by = dplyr::join_by("proxy")
    ) |>
    dplyr::filter(
      !(.data[["proxy"]] == "spd" &
        .data[["dataset_id"]] %in% vec_spd_unavailable)
    ) |>
    dplyr::select(
      dplyr::all_of(c("dataset_id", "variable")),
      age = "age_bp",
      value = "value_transformed"
    ) |>
    dplyr::relocate("age", .after = "dataset_id") |>
    tidyr::drop_na("value") |>
    dplyr::arrange(
      .data[["variable"]],
      .data[["dataset_id"]],
      .data[["age"]]
    ) |>
    tibble::as_tibble()

  vec_outside_variables <-
    res |>
    dplyr::filter(
      .data[["variable"]] %in% fraction_variables,
      .data[["value"]] < 0 | .data[["value"]] >= 1
    ) |>
    dplyr::pull("variable") |>
    unique()

  if (
    length(vec_outside_variables) > 0L
  ) {
    cli::cli_abort(
      c(
        "Land-use fractions must be at least 0 and below 1.",
        "x" = "Values outside [0, 1) in {.val {vec_outside_variables}}."
      )
    )
  }

  return(res)
}
