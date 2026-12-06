build_group_set_status <- function() {
  res <-
    tidyr::expand_grid(
      age_window = c("common_cohort", "native"),
      proxy = c("spd", "kk10"),
      climatezone = c("Arid", "Cold", "Polar")
    ) |>
    dplyr::mutate(
      profile_id = stringr::str_c(.data[["proxy"]], "_", .data[["age_window"]]),
      region = "Asia",
      is_estimable = !(.data[["proxy"]] == "kk10" &
        .data[["climatezone"]] == "Polar"),
      has_accepted_predictor_model = .data[["proxy"]] == "spd" &
        .data[["climatezone"]] == "Cold"
    ) |>
    dplyr::select(-dplyr::all_of("proxy"))

  return(res)
}

testthat::test_that("filter_human_proxy_group_set() returns each set", {
  data_status <-
    build_group_set_status()
  data_common <-
    select_human_proxy_common_groups(data_status = data_status)

  get_set <- function(group_set) {
    res <-
      filter_human_proxy_group_set(
        data_status = data_status,
        data_common_groups = data_common,
        group_set = group_set
      ) |>
      dplyr::filter(.data[["age_window"]] == "native") |>
      dplyr::arrange(.data[["profile_id"]], .data[["climatezone"]]) |>
      dplyr::mutate(
        key = stringr::str_c(.data[["profile_id"]], ":", .data[["climatezone"]])
      ) |>
      dplyr::pull("key")

    return(res)
  }

  testthat::expect_identical(
    get_set("all_estimable_groups"),
    c("kk10_native:Arid", "kk10_native:Cold",
      "spd_native:Arid", "spd_native:Cold", "spd_native:Polar")
  )
  testthat::expect_identical(
    get_set("common_groups"),
    c("kk10_native:Arid", "kk10_native:Cold",
      "spd_native:Arid", "spd_native:Cold")
  )
  # The converged common groups stay identical across proxies.
  testthat::expect_identical(
    get_set("common_groups_converged"),
    c("kk10_native:Arid", "spd_native:Arid")
  )
  testthat::expect_identical(
    get_set("all_estimable_groups_converged"),
    c("kk10_native:Arid", "kk10_native:Cold",
      "spd_native:Arid", "spd_native:Polar")
  )
})

testthat::test_that("filter_human_proxy_group_set() validates input", {
  data_status <-
    build_group_set_status()
  data_common <-
    select_human_proxy_common_groups(data_status = data_status)

  testthat::expect_error(
    filter_human_proxy_group_set(
      data_status = data_status,
      data_common_groups = data_common,
      group_set = "some_groups"
    ),
    regexp = "`group_set` must be one of"
  )
  testthat::expect_error(
    filter_human_proxy_group_set(
      data_status = dplyr::select(
        data_status, -"has_accepted_predictor_model"
      ),
      data_common_groups = data_common,
      group_set = "common_groups"
    ),
    regexp = "`data_status` must contain"
  )
  testthat::expect_error(
    filter_human_proxy_group_set(
      data_status = data_status,
      data_common_groups = dplyr::select(data_common, -"region"),
      group_set = "common_groups"
    ),
    regexp = "`data_common_groups` must contain"
  )
})
