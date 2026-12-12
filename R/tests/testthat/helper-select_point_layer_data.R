select_point_layer_data <- function(plot) {
  res <-
    ggplot2::ggplot_build(plot)[["data"]] |>
    purrr::keep(~ base::all(c("shape", "stroke") %in% base::names(.x))) |>
    purrr::pluck(1)

  return(res)
}
