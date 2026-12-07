# Test fixture: run-by-group status of two proxies in two windows.
build_group_set_status_fixture <- function() {
  res <-
    tidyr::expand_grid(
      age_window = c("common_cohort", "native"),
      proxy = c("spd", "kk10"),
      climatezone = c("Arid", "Cold", "Polar")
    ) |>
    dplyr::mutate(
      profile_id = stringr::str_c(
        .data[["proxy"]], "_", .data[["age_window"]]
      ),
      region = "Asia",
      is_estimable = !(.data[["proxy"]] == "kk10" &
        .data[["climatezone"]] == "Polar"),
      has_accepted_predictor_model = .data[["proxy"]] == "spd" &
        .data[["climatezone"]] == "Cold"
    ) |>
    dplyr::select(-dplyr::all_of("proxy"))

  return(res)
}
