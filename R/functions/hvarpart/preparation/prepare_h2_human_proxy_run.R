#' @title Prepare the H2 design of one human-proxy run
#' @description
#' Attach one human predictor to the climate predictors selected for each
#' climate-only unit of the run's window, and flag the groups in which the
#' human-proxy model can be estimated on the same ages as the climate unit.
#' @param data_predictors
#' Predicted predictor trends with columns `region`, `climatezone`,
#' `variable`, `age`, and `value`.
#' @param data_m2
#' m2 table of the run's age-window type, with columns `region`,
#' `climatezone`, and `m2`.
#' @param data_window
#' One-row data frame with columns `profile_id`, `human_proxy`,
#' `human_predictor`, `age_window`, `age_from`, `age_to`, and `window_id`
#' (a row of `prepare_h2_human_proxy_windows()`).
#' @param data_units
#' Climate-only units of `prepare_h2_climate_units()`.
#' @param data_climate
#' Selected climate predictors per unit, with columns `age_window`,
#' `window_id`, `region`, `climatezone`, `climate_predictors` (list), and
#' `climate_set`.
#' @param data_variation
#' Observed human-proxy variation of
#' `summarise_human_proxy_group_variation()`, with columns `human_proxy`,
#' `window_id`, `region`, `climatezone`, and `is_constant`.
#' @return
#' A tibble with one row per climate unit of the window and columns
#' `profile_id`, `human_proxy`, `human_predictor`, `age_window`, `window_id`,
#' `age_from`, `age_to`, `region`, `climatezone`, `data_merge` (age, the
#' selected climate predictors, and the human predictor), `m2` (aligned to
#' `data_merge`), `climate_predictors`, `climate_set`, `n_ages`,
#' `is_constant_observed_proxy`, `is_estimable_design`, and
#' `design_exclusion_reason`.
#' @details
#' A group is not estimable, with the first applicable reason, when no
#' climate predictor was selected (`"no_climate_predictor"`), the human
#' predictor has no complete trend (`"no_human_predictor"`), the group has no
#' observed value of the proxy in the window (`"no_observed_proxy"`), the
#' observed proxy takes a single value (`"constant_observed_proxy"`), or the
#' human predictor is missing at some age of the climate unit
#' (`"human_predictor_ages_differ"`). The last rule keeps the ages, and so
#' the response, identical across the human-proxy runs of a window.
#' Excluded groups keep the data that could be built, or an empty
#' `data_merge` and the climate unit's `m2`.
#' @examples
#' \dontrun{
#' prepare_h2_human_proxy_run(
#'   data_predictors = data_predictions,
#'   data_m2 = data_m2,
#'   data_window = data_window,
#'   data_units = data_units,
#'   data_climate = data_climate,
#'   data_variation = data_variation
#' )
#' }
prepare_h2_human_proxy_run <- function(
  data_predictors,
  data_m2,
  data_window,
  data_units,
  data_climate,
  data_variation
) {
  vec_window_columns <-
    c(
      "profile_id", "human_proxy", "human_predictor", "age_window",
      "age_from", "age_to", "window_id"
    )

  assertthat::assert_that(
    is.data.frame(data_window),
    nrow(data_window) == 1L,
    all(vec_window_columns %in% names(data_window)),
    msg = stringr::str_c(
      "`data_window` must be one row with `profile_id`, `human_proxy`,",
      "`human_predictor`, `age_window`, `age_from`, `age_to`, and",
      "`window_id`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.data.frame(data_units),
    all(c("age_window", "window_id", "region", "climatezone", "data_merge",
      "m2") %in% names(data_units)),
    msg = "`data_units` must be climate units of `prepare_h2_climate_units()`."
  )

  assertthat::assert_that(
    is.data.frame(data_climate),
    all(c("age_window", "window_id", "region", "climatezone",
      "climate_predictors", "climate_set") %in% names(data_climate)),
    msg = stringr::str_c(
      "`data_climate` must contain `age_window`, `window_id`, `region`,",
      "`climatezone`, `climate_predictors`, and `climate_set`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.data.frame(data_variation),
    all(c("human_proxy", "window_id", "region", "climatezone",
      "is_constant") %in% names(data_variation)),
    msg = stringr::str_c(
      "`data_variation` must contain `human_proxy`, `window_id`, `region`,",
      "`climatezone`, and `is_constant`.",
      sep = " "
    )
  )

  row_window <-
    data_window |>
    dplyr::select(dplyr::all_of(vec_window_columns)) |>
    as.list()

  data_window_units <-
    data_units |>
    dplyr::filter(
      .data[["age_window"]] == row_window[["age_window"]],
      .data[["window_id"]] == row_window[["window_id"]]
    ) |>
    dplyr::select(
      dplyr::all_of(c("region", "climatezone")),
      unit_merge = "data_merge",
      unit_m2 = "m2"
    )

  data_window_climate <-
    data_climate |>
    dplyr::filter(
      .data[["age_window"]] == row_window[["age_window"]],
      .data[["window_id"]] == row_window[["window_id"]]
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "region", "climatezone", "climate_predictors", "climate_set"
      ))
    )

  data_window_variation <-
    data_variation |>
    dplyr::filter(
      .data[["human_proxy"]] == row_window[["human_proxy"]],
      .data[["window_id"]] == row_window[["window_id"]]
    ) |>
    dplyr::select(
      dplyr::all_of(c("region", "climatezone")),
      is_constant_observed_proxy = "is_constant"
    )

  data_joined <-
    data_window_units |>
    dplyr::left_join(
      data_window_climate,
      by = dplyr::join_by("region", "climatezone")
    ) |>
    dplyr::left_join(
      data_window_variation,
      by = dplyr::join_by("region", "climatezone")
    ) |>
    dplyr::mutate(
      climate_predictors = purrr::map(
        .x = .data[["climate_predictors"]],
        .f = ~ {
          if (
            is.null(.x)
          ) {
            return(character(0))
          }

          as.character(.x)
        }
      )
    )

  list_designs <-
    purrr::pmap(
      .l = list(
        region = data_joined[["region"]],
        climatezone = data_joined[["climatezone"]],
        climate_predictors = data_joined[["climate_predictors"]],
        unit_merge = data_joined[["unit_merge"]],
        unit_m2 = data_joined[["unit_m2"]]
      ),
      .f = ~ {
        region <-
          ..1

        climatezone <-
          ..2

        climate_predictors <-
          ..3

        unit_merge <-
          ..4

        unit_m2 <-
          ..5

        list_empty <-
          list(data_merge = data.frame(), m2 = unit_m2, has_human = FALSE)

        if (
          length(climate_predictors) == 0L
        ) {
          return(list_empty)
        }

        data_design <-
          prepare_h2_hvarpart_data(
            data_predictors = data_predictors |>
              dplyr::filter(
                .data[["region"]] == .env[["region"]],
                .data[["climatezone"]] == .env[["climatezone"]]
              ),
            data_m2 = data_m2 |>
              dplyr::filter(
                .data[["region"]] == .env[["region"]],
                .data[["climatezone"]] == .env[["climatezone"]]
              ),
            human_predictor = row_window[["human_predictor"]],
            climate_predictors = climate_predictors,
            age_from = row_window[["age_from"]],
            age_to = row_window[["age_to"]]
          )

        if (
          nrow(data_design) != 1L ||
            nrow(data_design[["data_merge"]][[1]]) == 0L
        ) {
          return(list_empty)
        }

        data_merge <-
          data_design[["data_merge"]][[1]]

        res_design <-
          list(
            data_merge = data_merge,
            m2 = data_design[["m2"]][[1]],
            has_human = TRUE,
            is_same_ages = identical(
              as.numeric(data_merge[["age"]]),
              as.numeric(unit_merge[["age"]])
            )
          )

        return(res_design)
      }
    )

  res <-
    data_joined |>
    dplyr::mutate(
      data_merge = purrr::map(list_designs, "data_merge"),
      m2 = purrr::map(list_designs, "m2"),
      has_human = purrr::map_lgl(list_designs, "has_human"),
      is_same_ages = purrr::map_lgl(
        .x = list_designs,
        .f = ~ isTRUE(.x[["is_same_ages"]])
      ),
      n_ages = purrr::map_int(.data[["data_merge"]], nrow),
      design_exclusion_reason = dplyr::case_when(
        lengths(.data[["climate_predictors"]]) == 0L ~
          "no_climate_predictor",
        !.data[["has_human"]] ~ "no_human_predictor",
        is.na(.data[["is_constant_observed_proxy"]]) ~ "no_observed_proxy",
        .data[["is_constant_observed_proxy"]] ~ "constant_observed_proxy",
        !.data[["is_same_ages"]] ~ "human_predictor_ages_differ",
        .default = NA_character_
      ),
      is_estimable_design = is.na(.data[["design_exclusion_reason"]]),
      profile_id = row_window[["profile_id"]],
      human_proxy = row_window[["human_proxy"]],
      human_predictor = row_window[["human_predictor"]],
      age_window = row_window[["age_window"]],
      window_id = row_window[["window_id"]],
      age_from = row_window[["age_from"]],
      age_to = row_window[["age_to"]]
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "profile_id", "human_proxy", "human_predictor", "age_window",
        "window_id", "age_from", "age_to", "region", "climatezone",
        "data_merge", "m2", "climate_predictors", "climate_set", "n_ages",
        "is_constant_observed_proxy", "is_estimable_design",
        "design_exclusion_reason"
      ))
    ) |>
    tibble::as_tibble()

  return(res)
}
