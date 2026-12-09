build_pollen_retention_fixture <- function() {
  data_pollen <-
    tibble::tibble(
      dataset_id = c("1", "2", "3", "4"),
      levels = list(
        tibble::tibble(sample_id = c("a", "b", "c"), age = c(1500, 2500, 8200)),
        tibble::tibble(sample_id = c("d", "e"), age = c(3100, 4900)),
        tibble::tibble(
          sample_id = c("f", "g", "h", "i"),
          age = c(-50, 900, 1200, 2100)
        ),
        tibble::tibble(sample_id = "j", age = 7000)
      ),
      pollen_percentage = c(FALSE, TRUE, FALSE, FALSE)
    )

  data_meta <-
    tibble::tibble(
      dataset_id = c(1, 2, 3, 4, 5),
      region = c("Europe", "Europe", "Asia", NA, "Asia")
    )

  res <-
    list(
      data_pollen = data_pollen,
      data_meta = data_meta
    )

  return(res)
}
