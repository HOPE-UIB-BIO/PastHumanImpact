#' @title Build temporal compositions in two continental groups
#' @description
#' Long human, climate, and space contributions of continental-group-by-age
#' units: group `A` has eight units (1,000-4,500 BP in 500-year steps) with
#' human 0.10-0.45, climate 0.30, and space 0.10, except a negative human
#' contribution (-0.05) at 2,000 BP; group `B` has two units (1,000 and
#' 1,500 BP) with human 0.5 and 0.3, climate 0.2 and 0.1, and space 0.1 and
#' 0.2.
#' @return
#' A tibble with columns `region`, `age`, `predictor`, and `individual`,
#' three rows per unit.
#' @examples
#' \dontrun{
#' build_temporal_group_composition_fixture()
#' }
build_temporal_group_composition_fixture <- function() {
  vec_ages_a <-
    base::seq(
      from = 1000,
      to = 4500,
      by = 500
    )

  vec_human_a <-
    base::seq(
      from = 0.10,
      to = 0.45,
      by = 0.05
    )

  data_units <-
    dplyr::bind_rows(
      tibble::tibble(
        region = "A",
        age = vec_ages_a,
        human = dplyr::if_else(
          condition = vec_ages_a == 2000,
          true = -0.05,
          false = vec_human_a
        ),
        climate = 0.30,
        space = 0.10
      ),
      tibble::tibble(
        region = "B",
        age = c(1000, 1500),
        human = c(0.5, 0.3),
        climate = c(0.2, 0.1),
        space = c(0.1, 0.2)
      )
    )

  res <-
    data_units |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(c("human", "climate", "space")),
      names_to = "predictor",
      values_to = "individual"
    )

  return(res)
}
