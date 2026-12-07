#' @title Compute the agreement of two m2 matrices at their shared ages
#' @description
#' Compare, per region and climate zone, the m2 matrix of a wider age window
#' with a reference m2 matrix at the ages both contain, so that a longer
#' window can be shown not to change the response at the shared ages.
#' @param data_m2_native
#' Data frame with columns `region`, `climatezone`, and `m2` (matrices with
#' ages as row and column names).
#' @param data_m2_reference
#' Data frame with the same columns, holding the reference matrices.
#' @param tolerance
#' Non-negative numeric scalar, the largest absolute difference counted as
#' equal.
#' @return
#' A tibble with columns `region`, `climatezone`, `n_ages_shared` (integer),
#' `is_same_missing_pattern`, `max_abs_difference` (NA when no pair of
#' shared entries is observed in both), and `is_equal`, one row per group
#' present in either input, sorted by region and climate zone.
#' @details
#' m2 is stored as a lower triangle with NA above the diagonal; the missing
#' entries of both matrices must coincide at the shared ages.
#' @examples
#' \dontrun{
#' compute_m2_overlap_check(
#'   data_m2_native = data_m2_native,
#'   data_m2_reference = data_m2_filtered,
#'   tolerance = 1e-8
#' )
#' }
compute_m2_overlap_check <- function(
  data_m2_native,
  data_m2_reference,
  tolerance
) {
  vec_columns <-
    c("region", "climatezone", "m2")

  assertthat::assert_that(
    is.data.frame(data_m2_native),
    is.data.frame(data_m2_reference),
    all(vec_columns %in% names(data_m2_native)),
    all(vec_columns %in% names(data_m2_reference)),
    msg = stringr::str_c(
      "`data_m2_native` and `data_m2_reference` must contain `region`,",
      "`climatezone`, and `m2`.",
      sep = " "
    )
  )

  assertthat::assert_that(
    is.numeric(tolerance),
    length(tolerance) == 1L,
    !is.na(tolerance),
    tolerance >= 0,
    msg = "`tolerance` must be a non-negative numeric scalar."
  )

  res <-
    data_m2_native |>
    dplyr::select(
      dplyr::all_of(c("region", "climatezone")),
      m2_native = "m2"
    ) |>
    dplyr::full_join(
      data_m2_reference |>
        dplyr::select(
          dplyr::all_of(c("region", "climatezone")),
          m2_reference = "m2"
        ),
      by = dplyr::join_by("region", "climatezone")
    ) |>
    dplyr::mutate(
      vec_ages_shared = purrr::map2(
        .x = .data[["m2_native"]],
        .y = .data[["m2_reference"]],
        .f = ~ intersect(colnames(.x), colnames(.y))
      ),
      n_ages_shared = lengths(.data[["vec_ages_shared"]]),
      list_shared = purrr::pmap(
        .l = list(
          .data[["m2_native"]],
          .data[["m2_reference"]],
          .data[["vec_ages_shared"]]
        ),
        .f = ~ list(
          native = as.matrix(..1)[..3, ..3, drop = FALSE],
          reference = as.matrix(..2)[..3, ..3, drop = FALSE]
        )
      ),
      is_same_missing_pattern = purrr::map_lgl(
        .x = .data[["list_shared"]],
        .f = ~ identical(is.na(.x[["native"]]), is.na(.x[["reference"]]))
      ),
      max_abs_difference = purrr::map_dbl(
        .x = .data[["list_shared"]],
        .f = ~ {
          vec_difference <-
            abs(.x[["native"]] - .x[["reference"]])

          if (
            all(is.na(vec_difference))
          ) {
            return(NA_real_)
          }

          max(vec_difference, na.rm = TRUE)
        }
      ),
      is_equal = .data[["is_same_missing_pattern"]] &
        .data[["max_abs_difference"]] <= tolerance
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "region", "climatezone", "n_ages_shared", "is_same_missing_pattern",
        "max_abs_difference", "is_equal"
      ))
    ) |>
    dplyr::arrange(.data[["region"]], .data[["climatezone"]]) |>
    tibble::as_tibble()

  return(res)
}
