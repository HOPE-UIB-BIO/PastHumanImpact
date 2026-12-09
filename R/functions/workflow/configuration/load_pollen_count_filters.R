#' @title Load the pollen-count filter registry
#' @description
#' Read the registry of pollen-count filter settings, one row per supported
#' setting of `filter_all_data()`, and check that it is complete and
#' consistent before a pipeline uses it.
#' @param path
#' Character scalar path of the registry CSV file.
#' @return
#' A tibble with one row per filter setting and the columns
#' `pollen_count_filter_id`, `min_n_grains`, `target_n_grains`,
#' `percentage_samples`, `maximum_age_extrapolation`, `min_n_levels`
#' (numeric), `filter_role` (`canonical` or `sensitivity`),
#' `h1_configuration_reference`, `h1_inputs_table_folder`, and
#' `description`.
#' @details
#' The function stops with an error when a column is missing, an identifier,
#' configuration reference, or table folder is missing or duplicated, a count
#' setting is missing or negative, `min_n_grains` exceeds `target_n_grains`,
#' `percentage_samples` lies outside 0 to 100, a role is unknown, or the
#' registry does not have exactly one canonical setting.
#' @examples
#' \dontrun{
#' load_pollen_count_filters(
#'   here::here("R/analyses/00_profiles/pollen_count_filters.csv")
#' )
#' }
load_pollen_count_filters <- function(path) {
  assertthat::assert_that(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    file.exists(path),
    msg = "`path` must identify an existing pollen-count filter CSV file."
  )

  vec_key_columns <-
    c(
      "pollen_count_filter_id",
      "h1_configuration_reference",
      "h1_inputs_table_folder"
    )

  vec_count_columns <-
    c(
      "min_n_grains",
      "target_n_grains",
      "percentage_samples",
      "maximum_age_extrapolation",
      "min_n_levels"
    )

  vec_required_columns <-
    c(
      "pollen_count_filter_id",
      vec_count_columns,
      "filter_role",
      "h1_configuration_reference",
      "h1_inputs_table_folder",
      "description"
    )

  data_filters_text <-
    readr::read_csv(
      file = path,
      col_types = readr::cols(.default = readr::col_character())
    )

  assertthat::assert_that(
    all(vec_required_columns %in% names(data_filters_text)),
    nrow(data_filters_text) > 0L,
    msg = "The pollen-count filter registry is missing required columns."
  )

  data_filters_raw <-
    data_filters_text |>
    dplyr::mutate(
      dplyr::across(
        .cols = dplyr::all_of(vec_count_columns),
        .fns = readr::parse_double
      )
    )

  is_key_valid <-
    vec_key_columns |>
    purrr::map_lgl(
      .f = ~ {
        vec_values <-
          data_filters_raw[[.x]]

        all(!is.na(vec_values)) &&
          all(nzchar(vec_values)) &&
          !anyDuplicated(vec_values)
      }
    ) |>
    all()

  is_count_valid <-
    vec_count_columns |>
    purrr::map_lgl(
      .f = ~ {
        vec_values <-
          data_filters_raw[[.x]]

        all(!is.na(vec_values)) && all(vec_values >= 0)
      }
    ) |>
    all()

  assertthat::assert_that(
    is_key_valid,
    is_count_valid,
    msg = stringr::str_c(
      "Pollen-count filter identifiers, references, and table folders must ",
      "be unique and non-empty, and count settings non-negative."
    )
  )

  assertthat::assert_that(
    all(
      data_filters_raw[["min_n_grains"]] <=
        data_filters_raw[["target_n_grains"]]
    ),
    all(data_filters_raw[["percentage_samples"]] <= 100),
    all(data_filters_raw[["filter_role"]] %in% c("canonical", "sensitivity")),
    sum(data_filters_raw[["filter_role"]] == "canonical") == 1L,
    msg = stringr::str_c(
      "Pollen-count filter settings are inconsistent: the sample minimum ",
      "must not exceed the target, percentages must lie in 0-100, and ",
      "exactly one setting must be canonical."
    )
  )

  res <-
    data_filters_raw |>
    dplyr::select(dplyr::all_of(vec_required_columns))

  return(res)
}
