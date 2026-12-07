#' @title Resolve the age windows of the H2 human-proxy runs
#' @description
#' Give every H2 human-proxy profile its age window: the shared main window
#' for the common-cohort profiles, and the proxy's native coverage, capped at
#' the response window, for the native profiles.
#' @param data_profiles
#' Data frame with one row per H2 profile and columns `profile_id`,
#' `human_proxy`, `age_window` (`"common_cohort"` or `"native"`), and
#' `proxy_support`.
#' @param data_values
#' Observed human-proxy values with columns `proxy`, `support`, `age_bp`,
#' and `value_transformed`.
#' @param main_window
#' Numeric vector of length two, the youngest and oldest age (cal yr BP) of
#' the main window.
#' @param response_window
#' Numeric vector of length two, the youngest and oldest age (cal yr BP) at
#' which the response can be computed.
#' @param proxy_predictors
#' Named character vector mapping each human proxy to the name of its
#' predictor variable in the temporal-model predictions.
#' @return
#' A tibble with one row per profile, in the order of `data_profiles`, and
#' columns `profile_id`, `human_proxy`, `human_predictor`, `age_window`,
#' `age_from`, `age_to`, and `window_id` (`"<age_from>_<age_to>"`).
#' @details
#' The native window is the range of ages with a non-missing value of the
#' proxy on the profile's support, intersected with `response_window`. The
#' function stops with an error when that range is empty.
#' @examples
#' \dontrun{
#' prepare_h2_human_proxy_windows(
#'   data_profiles = data_profiles,
#'   data_values = data_human_proxy_values
#' )
#' }
prepare_h2_human_proxy_windows <- function(
  data_profiles,
  data_values,
  main_window = c(2000, 8000),
  response_window = c(500, 8500),
  proxy_predictors = c(
    spd = "sqrt_spd",
    kk10 = "kk10",
    hyde_3_5_land_use = "hyde_3_5_land_use"
  )
) {
  assertthat::assert_that(
    is.data.frame(data_profiles),
    all(c("profile_id", "human_proxy", "age_window", "proxy_support") %in%
      names(data_profiles)),
    !anyDuplicated(data_profiles[["profile_id"]]),
    msg = stringr::str_c(
      "`data_profiles` must be a data frame with unique `profile_id` and",
      "columns `human_proxy`, `age_window`, and `proxy_support`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.data.frame(data_values),
    all(c("proxy", "support", "age_bp", "value_transformed") %in%
      names(data_values)),
    msg = stringr::str_c(
      "`data_values` must contain `proxy`, `support`, `age_bp`, and",
      "`value_transformed`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.character(proxy_predictors),
    !is.null(names(proxy_predictors)),
    all(data_profiles[["human_proxy"]] %in% names(proxy_predictors)),
    msg = "Every `human_proxy` must be named in `proxy_predictors`."
  )

  assertthat::assert_that(
    all(data_profiles[["age_window"]] %in% c("common_cohort", "native")),
    msg = "`age_window` must be \"common_cohort\" or \"native\"."
  )

  assertthat::assert_that(
    is.numeric(main_window),
    length(main_window) == 2L,
    !anyNA(main_window),
    main_window[1] <= main_window[2],
    msg = "`main_window` must be two increasing ages."
  )

  assertthat::assert_that(
    is.numeric(response_window),
    length(response_window) == 2L,
    !anyNA(response_window),
    response_window[1] <= response_window[2],
    msg = "`response_window` must be two increasing ages."
  )

  data_native <-
    data_profiles |>
    dplyr::distinct(
      dplyr::across(dplyr::all_of(c("human_proxy", "proxy_support")))
    ) |>
    dplyr::mutate(
      native_range = purrr::map2(
        .x = .data[["human_proxy"]],
        .y = .data[["proxy_support"]],
        .f = ~ {
          vec_ages <-
            data_values |>
            dplyr::filter(
              .data[["proxy"]] == .x,
              .data[["support"]] == .y,
              !is.na(.data[["value_transformed"]]),
              .data[["age_bp"]] >= response_window[1],
              .data[["age_bp"]] <= response_window[2]
            ) |>
            dplyr::pull("age_bp")

          if (
            length(vec_ages) == 0L
          ) {
            cli::cli_abort(
              "The native window of {.val {(.x)}} on {.val {(.y)}} is empty."
            )
          }

          range(vec_ages)
        }
      )
    )

  res <-
    data_profiles |>
    dplyr::left_join(
      data_native,
      by = dplyr::join_by("human_proxy", "proxy_support")
    ) |>
    dplyr::mutate(
      human_predictor = unname(proxy_predictors[.data[["human_proxy"]]]),
      is_native = .data[["age_window"]] == "native",
      age_from = dplyr::if_else(
        .data[["is_native"]],
        purrr::map_dbl(.data[["native_range"]], 1),
        main_window[1]
      ),
      age_to = dplyr::if_else(
        .data[["is_native"]],
        purrr::map_dbl(.data[["native_range"]], 2),
        main_window[2]
      ),
      window_id = stringr::str_c(
        format(.data[["age_from"]], scientific = FALSE, trim = TRUE),
        "_",
        format(.data[["age_to"]], scientific = FALSE, trim = TRUE)
      )
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "profile_id", "human_proxy", "human_predictor", "age_window",
        "age_from", "age_to", "window_id"
      ))
    ) |>
    tibble::as_tibble()

  return(res)
}
