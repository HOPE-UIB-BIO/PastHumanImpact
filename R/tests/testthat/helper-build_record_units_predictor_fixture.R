build_record_units_predictor_fixture <- function(
  dataset_id,
  temp,
  age = NULL,
  window_id = "w1"
) {
  res <-
    tibble::tibble(
      window_id = window_id,
      dataset_id = dataset_id,
      data_merge = purrr::map(
        temp,
        ~ tibble::tibble(
          age = if (
            is.null(age)
          ) {
            2000 + 500 * (base::seq_along(.x) - 1)
          } else {
            age
          },
          temp = .x,
          spd = base::seq_along(.x) / 10
        )
      )
    )

  return(res)
}
