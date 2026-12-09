#' @title Prepare the record categories of spatial H1 for the summaries
#' @description
#' Stack the overlap categories of every record-level overlap run, attach
#' each record's continental group and region, and repeat the records
#' shared by the three main proxies as a second record set.
#' @param data_specifications
#' Output of `build_human_overlap_specifications()` with columns `model_id`
#' and `analytical_unit`.
#' @param list_overlap_results
#' Named list of the public tables of each overlap run, named by overlap
#' profile ID; `table_h1_overlap_categories` (with `dataset_id`) is used.
#' @param data_meta
#' Record metadata with columns `dataset_id`, `region` (the continental
#' group), and `climatezone` (the region), one row per record.
#' @param data_shared_units
#' Units shared by the three main proxies with columns `analysis` and
#' `dataset_id`; rows with `analysis == "spatial_h1"` are used.
#' @return
#' A tibble with `record_set` (`"all_estimable"` or `"main_shared"`), the
#' columns of `table_h1_overlap_categories`, `region`, and `climatezone`.
#' @details
#' The `all_estimable` set holds every record of the category tables; the
#' `main_shared` set holds the same rows restricted to the shared records.
#' @examples
#' \dontrun{
#' prepare_human_overlap_record_categories(
#'   data_specifications = specifications,
#'   list_overlap_results = overlap_results,
#'   data_meta = meta,
#'   data_shared_units = shared_units
#' )
#' }
prepare_human_overlap_record_categories <- function(
  data_specifications,
  list_overlap_results,
  data_meta,
  data_shared_units
) {
  assertthat::assert_that(
    is.data.frame(data_specifications),
    all(c("model_id", "analytical_unit") %in% names(data_specifications)),
    is.list(list_overlap_results),
    is.data.frame(data_meta),
    all(c("dataset_id", "region", "climatezone") %in% names(data_meta)),
    !anyDuplicated(data_meta[["dataset_id"]]),
    is.data.frame(data_shared_units),
    all(c("analysis", "dataset_id") %in% names(data_shared_units)),
    msg = "Overlap record-category inputs do not satisfy the contract."
  )

  vec_record_profiles <-
    data_specifications |>
    dplyr::filter(.data[["analytical_unit"]] == "within_dataset") |>
    dplyr::pull("model_id")

  assertthat::assert_that(
    all(vec_record_profiles %in% names(list_overlap_results)),
    msg = "Overlap record-category inputs do not satisfy the contract."
  )

  data_categories <-
    list_overlap_results[vec_record_profiles] |>
    purrr::map("table_h1_overlap_categories") |>
    dplyr::bind_rows() |>
    dplyr::left_join(
      data_meta |>
        dplyr::select(dplyr::all_of(c("dataset_id", "region", "climatezone"))),
      by = dplyr::join_by("dataset_id"),
      relationship = "many-to-one"
    )

  data_shared <-
    data_shared_units |>
    dplyr::filter(.data[["analysis"]] == "spatial_h1") |>
    dplyr::distinct(.data[["dataset_id"]])

  res <-
    dplyr::bind_rows(
      all_estimable = data_categories,
      main_shared = data_categories |>
        dplyr::semi_join(
          data_shared,
          by = dplyr::join_by("dataset_id")
        ),
      .id = "record_set"
    )

  return(res)
}
