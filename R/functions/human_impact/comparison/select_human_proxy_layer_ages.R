#' @title Select ages close to a proxy's source layers
#' @description
#' Keep the analysis ages that lie within a tolerance of a source layer of a
#' gridded proxy, so a sensitivity run can avoid ages whose value is
#' interpolated far from any source layer.
#' @param target_ages_bp
#' Numeric vector of analysis ages (years BP), for example the 500-year grid.
#' @param source_ages_bp
#' Numeric vector of the proxy's source-layer ages (years BP).
#' @param max_distance_years
#' Non-negative numeric scalar. An analysis age is kept when its distance to
#' the nearest source layer is at most this value. Default 50.
#' @return
#' Numeric vector of the kept analysis ages, unique and sorted increasingly.
#' Empty when no age qualifies.
#' @details
#' Missing ages in either input are an error.
#' @examples
#' \dontrun{
#' select_human_proxy_layer_ages(
#'   target_ages_bp = seq(2000, 8000, by = 500),
#'   source_ages_bp = c(7950, 6950, 5950),
#'   max_distance_years = 50
#' )
#' }
select_human_proxy_layer_ages <- function(
  target_ages_bp,
  source_ages_bp,
  max_distance_years = 50
) {
  assertthat::assert_that(
    is.numeric(target_ages_bp),
    !anyNA(target_ages_bp),
    is.numeric(source_ages_bp),
    length(source_ages_bp) > 0L,
    !anyNA(source_ages_bp),
    is.numeric(max_distance_years),
    length(max_distance_years) == 1L,
    !is.na(max_distance_years),
    max_distance_years >= 0,
    msg = "Layer-age inputs do not satisfy the contract."
  )

  vec_distance <-
    unique(target_ages_bp) |>
    purrr::map_dbl(
      .f = ~ min(abs(source_ages_bp - .x))
    )

  res <-
    unique(target_ages_bp)[vec_distance <= max_distance_years] |>
    sort() |>
    as.numeric()

  return(res)
}
