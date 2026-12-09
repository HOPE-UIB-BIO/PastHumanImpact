#' @title Add climate principal components to one analytical unit
#' @description
#' Compute principal components of the climate candidates within one unit
#' and append the leading components that together explain at least a set
#' share of the climate variance, as an alternative climate block.
#' @param data_source
#' Data frame of one analytical unit with the climate candidate columns.
#' @param climate_candidates
#' Character vector of climate columns.
#' @param min_variance_explained
#' Numeric scalar in (0, 1]. The smallest number of leading components whose
#' cumulative share of variance reaches this value is kept. Default 0.9.
#' @param column_prefix
#' Character scalar prefix of the component columns. Default
#' `"climate_pc_"`.
#' @return
#' `data_source` with `length(climate_candidates)` numeric columns
#' `<column_prefix>1`, `<column_prefix>2`, ... appended. Kept components hold
#' their scores; the other columns are `NA`.
#' @details
#' Only candidates that are finite in every row and not constant enter the
#' analysis (the same validity rule as the climate selection); they are
#' centred and scaled to unit variance before `stats::prcomp()`. With one
#' valid candidate the first column holds its standardised values. Without a
#' valid candidate, or with fewer than two rows, every component column is
#' `NA`. Signs of components are arbitrary.
#' @examples
#' \dontrun{
#' prepare_climate_principal_component_columns(
#'   data_source = data_record,
#'   climate_candidates = c("temp_annual", "temp_cold")
#' )
#' }
prepare_climate_principal_component_columns <- function(
  data_source,
  climate_candidates,
  min_variance_explained = 0.9,
  column_prefix = "climate_pc_"
) {
  assertthat::assert_that(
    is.data.frame(data_source),
    is.character(climate_candidates),
    length(climate_candidates) > 0L,
    all(climate_candidates %in% names(data_source)),
    is.numeric(min_variance_explained),
    length(min_variance_explained) == 1L,
    !is.na(min_variance_explained),
    min_variance_explained > 0,
    min_variance_explained <= 1,
    assertthat::is.string(column_prefix),
    msg = "Climate-component inputs do not satisfy the contract."
  )

  n_rows <-
    nrow(data_source)

  vec_valid <-
    climate_candidates |>
    purrr::keep(
      .p = ~ {
        vec_values <- as.numeric(data_source[[.x]])

        n_rows > 1L &&
          all(is.finite(vec_values)) &&
          dplyr::n_distinct(vec_values) > 1L
      }
    )

  vec_column_names <-
    stringr::str_c(column_prefix, seq_along(climate_candidates))

  mat_scores <-
    matrix(
      data = NA_real_,
      nrow = n_rows,
      ncol = length(climate_candidates)
    )

  if (
    length(vec_valid) > 0L
  ) {
    mat_scaled <-
      data_source |>
      dplyr::select(dplyr::all_of(vec_valid)) |>
      as.matrix() |>
      base::scale(center = TRUE, scale = TRUE)

    mod_pca <-
      stats::prcomp(mat_scaled, center = FALSE, scale. = FALSE)

    vec_share <-
      cumsum(mod_pca[["sdev"]]^2) / sum(mod_pca[["sdev"]]^2)

    n_kept <-
      which(vec_share >= min_variance_explained - 1e-12)[1]

    mat_scores[, seq_len(n_kept)] <-
      mod_pca[["x"]][, seq_len(n_kept), drop = FALSE]
  }

  data_scores <-
    mat_scores |>
    as.data.frame() |>
    rlang::set_names(vec_column_names) |>
    tibble::as_tibble()

  res <-
    dplyr::bind_cols(data_source, data_scores)

  return(res)
}
