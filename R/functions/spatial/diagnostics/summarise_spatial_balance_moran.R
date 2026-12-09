#' @title Summarise Moran's I of record balances before and after control
#' @description
#' Pair the Moran's I of the record-level human-minus-climate balance before
#' (`unfiltered`) and after (`residual`) dbMEM spatial control for every
#' run, profile, and spatial scope.
#' @param data_moran
#' Moran diagnostics of `fit_spatial_importance()` with columns
#' `profile_id`, `profile`, `stage` (`unfiltered`, `residual`),
#' `spatial_scope`, `spatial_group`, `distance_km`, `n_records`, `moran_i`,
#' `p_greater`, and `positive_autocorrelation`.
#' @return
#' A tibble with one row per `profile_id`, `profile`, `spatial_scope`, and
#' `spatial_group`: `distance_km`, `n_records`, `moran_i_before`,
#' `p_greater_before`, `positive_before`, `moran_i_after`,
#' `p_greater_after`, `positive_after`, and `moved_towards_zero`
#' (`abs(after) < abs(before)`).
#' @details
#' Rows without both stages keep `NA` for the missing stage.
#' @examples
#' \dontrun{
#' summarise_spatial_balance_moran(moran_diagnostics)
#' }
summarise_spatial_balance_moran <- function(data_moran) {
  vec_keys <-
    c("profile_id", "profile", "spatial_scope", "spatial_group")

  assertthat::assert_that(
    is.data.frame(data_moran),
    all(c(vec_keys, "stage", "distance_km", "n_records", "moran_i",
      "p_greater", "positive_autocorrelation") %in% names(data_moran)),
    all(data_moran[["stage"]] %in% c("unfiltered", "residual")),
    msg = "Balance Moran inputs do not satisfy the contract."
  )

  res <-
    data_moran |>
    dplyr::mutate(
      stage = dplyr::if_else(
        .data[["stage"]] == "unfiltered",
        "before",
        "after"
      )
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        vec_keys, "distance_km", "n_records", "stage", "moran_i",
        "p_greater", "positive_autocorrelation"
      ))
    ) |>
    dplyr::rename(positive = "positive_autocorrelation") |>
    tidyr::pivot_wider(
      names_from = "stage",
      values_from = c("moran_i", "p_greater", "positive")
    ) |>
    dplyr::mutate(
      moved_towards_zero =
        abs(.data[["moran_i_after"]]) < abs(.data[["moran_i_before"]])
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        vec_keys, "distance_km", "n_records", "moran_i_before",
        "p_greater_before", "positive_before", "moran_i_after",
        "p_greater_after", "positive_after", "moved_towards_zero"
      ))
    )

  return(res)
}
