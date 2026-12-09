#' @title Build record subsets for spatial robustness checks
#' @description
#' List the records kept in every subset of the spatial robustness checks:
#' all records, each repetition of spatial thinning, and each omission of
#' one continental region or one climate zone.
#' @param data_records
#' Records with columns `model_id`, `region`, and `climatezone`.
#' @param data_thinning
#' Retention ledger from `select_spatial_thinning()` with columns
#' `model_id`, `distance_km`, and `repetition`, built on `data_records`.
#' @return
#' A tibble with one row per subset and kept record: `subset_id`, `check`
#' (`all_records`, `thinning`, `leave_region_out`,
#' `leave_climatezone_out`), `distance_km`, `repetition`, `omitted_group`,
#' and `model_id`.
#' @details
#' Subset identifiers are `all_records`,
#' `thinning__<distance>km__<repetition>`, `leave_region_out__<region>`, and
#' `leave_climatezone_out__<zone>`. Omissions follow the regions and zones
#' present in `data_records`, sorted.
#' @examples
#' \dontrun{
#' build_spatial_robustness_subsets(records, thinning_ledger)
#' }
build_spatial_robustness_subsets <- function(
  data_records,
  data_thinning
) {
  assertthat::assert_that(
    is.data.frame(data_records),
    all(c("model_id", "region", "climatezone") %in% names(data_records)),
    !anyDuplicated(data_records[["model_id"]]),
    is.data.frame(data_thinning),
    all(c("model_id", "distance_km", "repetition") %in%
      names(data_thinning)),
    all(data_thinning[["model_id"]] %in% data_records[["model_id"]]),
    msg = "Spatial robustness subset inputs do not satisfy the contract."
  )

  data_all <-
    data_records |>
    dplyr::select(dplyr::all_of("model_id")) |>
    dplyr::mutate(
      subset_id = "all_records",
      check = "all_records",
      distance_km = NA_real_,
      repetition = NA_integer_,
      omitted_group = NA_character_
    )

  data_thin <-
    data_thinning |>
    dplyr::mutate(
      distance_km = as.numeric(.data[["distance_km"]]),
      repetition = as.integer(.data[["repetition"]]),
      subset_id = stringr::str_c(
        "thinning__", .data[["distance_km"]], "km__",
        stringr::str_pad(.data[["repetition"]], width = 3, pad = "0")
      ),
      check = "thinning",
      omitted_group = NA_character_
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "model_id", "subset_id", "check", "distance_km", "repetition",
        "omitted_group"
      ))
    )

  list_leave_out <-
    c(region = "leave_region_out", climatezone = "leave_climatezone_out") |>
    purrr::imap(
      .f = ~ {
        value_check <- .x

        value_column <- .y

        data_records |>
          dplyr::pull(value_column) |>
          as.character() |>
          unique() |>
          sort() |>
          purrr::map(
            .f = ~ data_records |>
              dplyr::filter(as.character(.data[[value_column]]) != .x) |>
              dplyr::select(dplyr::all_of("model_id")) |>
              dplyr::mutate(
                subset_id = stringr::str_c(value_check, "__", .x),
                check = value_check,
                distance_km = NA_real_,
                repetition = NA_integer_,
                omitted_group = .x
              )
          ) |>
          dplyr::bind_rows()
      }
    )

  res <-
    dplyr::bind_rows(
      data_all,
      data_thin,
      list_leave_out[["region"]],
      list_leave_out[["climatezone"]]
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "subset_id", "check", "distance_km", "repetition", "omitted_group",
        "model_id"
      ))
    )

  return(res)
}
