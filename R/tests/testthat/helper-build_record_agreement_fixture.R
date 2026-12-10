#' @title Build a record-balance fixture for the proxy-agreement count
#' @description
#' Long record-level zero-truncated balances of three records for the three
#' main proxies plus expert events. Record `rec_a` is human-dominant for SPD
#' and HYDE 3.5 land use, `rec_b` for none, and `rec_c` for KK10 and HYDE
#' 3.5 land use, with an SPD balance of exactly zero. Events are
#' human-dominant for every record. Rows are not ordered by record.
#' @return
#' A tibble with columns `human_proxy`, `dataset_id`, `region`,
#' `climatezone`, `long`, `lat`, and `zero_balance`.
#' @examples
#' \dontrun{
#' build_record_agreement_fixture()
#' }
build_record_agreement_fixture <- function() {
  data_records <-
    tibble::tibble(
      dataset_id = c("rec_c", "rec_a", "rec_b"),
      region = c("Asia", "Europe", "North America"),
      climatezone = c("Arid", "Temperate", "Cold - Warm Summer"),
      long = c(80.5, 10.25, -100),
      lat = c(40, 50.5, 45)
    )

  data_balances <-
    tibble::tribble(
      ~human_proxy, ~dataset_id, ~zero_balance,
      "spd", "rec_c", 0,
      "kk10", "rec_c", 0.5,
      "hyde_3_5_land_use", "rec_c", 0.9,
      "events", "rec_c", 1,
      "spd", "rec_a", 0.4,
      "kk10", "rec_a", -0.2,
      "hyde_3_5_land_use", "rec_a", 0.1,
      "events", "rec_a", 1,
      "spd", "rec_b", -0.3,
      "kk10", "rec_b", -1,
      "hyde_3_5_land_use", "rec_b", -0.05,
      "events", "rec_b", 1
    )

  res <-
    data_balances |>
    dplyr::left_join(
      data_records,
      by = dplyr::join_by("dataset_id")
    ) |>
    dplyr::relocate(
      dplyr::all_of("zero_balance"),
      .after = dplyr::last_col()
    )

  return(res)
}
