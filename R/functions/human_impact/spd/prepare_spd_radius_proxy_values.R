#' @title Prepare strict-radius SPD values in the human-proxy layer contract
#' @description
#' Convert the SPD of one or more strict radii (no fallback) to the
#' record-level human-proxy value contract, square-root transformed as in
#' every model run, with the values of records whose SPD is unavailable at
#' that radius set to missing.
#' @param data_spd_by_radius
#' The public SPD radius product (`data_spd_by_radius` of the SPD store) with
#' columns `dataset_id`, `radius_km`, `available` (logical), and `spd` (a
#' list of data frames with columns `age` and `value`).
#' @param radius_km
#' Numeric vector of strict radii in kilometres; each must occur in
#' `data_spd_by_radius`.
#' @param age_min
#' Youngest age (years BP) to keep.
#' @param age_max
#' Oldest age (years BP) to keep.
#' @param age_step
#' Age step (years) of the retained grid, starting at `age_min`.
#' @return
#' A tibble in the contract of `prepare_human_proxy_values()`: `dataset_id`
#' (character), `age_bp`, `proxy` (`"spd"`), `support`
#' (`"radius_<radius>km"`), `radius_km`, `value`, `value_transformed`, and
#' `is_native_layer`, one row per record, radius, and retained age.
#' @details
#' The SPD is annual, so every retained age is a native layer. A record whose
#' radius is flagged as unavailable (fewer radiocarbon dates than the SPD
#' minimum, stored as a zero series) receives `NA` at that radius, matching
#' the treatment of records without SPD in the single-proxy H1 inputs.
#' @examples
#' \dontrun{
#' prepare_spd_radius_proxy_values(
#'   data_spd_by_radius = data_spd_by_radius,
#'   radius_km = c(250, 500)
#' )
#' }
prepare_spd_radius_proxy_values <- function(
  data_spd_by_radius,
  radius_km,
  age_min = 2000,
  age_max = 11500,
  age_step = 500
) {
  assertthat::assert_that(
    is.data.frame(data_spd_by_radius),
    all(
      c("dataset_id", "radius_km", "available", "spd") %in%
        names(data_spd_by_radius)
    ),
    is.list(data_spd_by_radius[["spd"]]),
    is.logical(data_spd_by_radius[["available"]]),
    is.numeric(radius_km),
    length(radius_km) > 0L,
    all(radius_km %in% data_spd_by_radius[["radius_km"]]),
    is.numeric(age_min),
    is.numeric(age_max),
    age_min < age_max,
    is.numeric(age_step),
    age_step > 0,
    msg = "Strict-radius SPD inputs do not satisfy the contract."
  )

  res <-
    radius_km |>
    purrr::map(
      .f = ~ {
        value_radius <- .x

        data_radius <-
          data_spd_by_radius |>
          dplyr::filter(.data[["radius_km"]] == value_radius) |>
          dplyr::mutate(
            dataset_id = as.character(.data[["dataset_id"]]),
            distance = as.numeric(.data[["radius_km"]])
          )

        data_availability <-
          data_radius |>
          dplyr::select(dplyr::all_of(c("dataset_id", "available")))

        prepare_spd_human_proxy_input(
          data_spd = data_radius |>
            dplyr::select(dplyr::all_of(c("dataset_id", "distance", "spd"))),
          age_min = age_min,
          age_max = age_max,
          age_step = age_step
        ) |>
          dplyr::left_join(
            data_availability,
            by = dplyr::join_by("dataset_id"),
            relationship = "many-to-one"
          ) |>
          dplyr::mutate(
            support = stringr::str_c("radius_", value_radius, "km"),
            value = dplyr::if_else(
              .data[["available"]] %in% TRUE,
              .data[["spd"]],
              NA_real_
            )
          ) |>
          prepare_human_proxy_values(
            proxy = "spd",
            native_ages_bp = base::seq(from = age_min, to = age_max, by = 1),
            transformation = "square_root"
          )
      }
    ) |>
    dplyr::bind_rows()

  return(res)
}
