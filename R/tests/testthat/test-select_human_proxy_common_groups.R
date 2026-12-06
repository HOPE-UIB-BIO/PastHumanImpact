testthat::test_that("select_human_proxy_common_groups() intersects runs", {
  data_status <-
    tidyr::expand_grid(
      age_window = c("common_cohort", "native"),
      profile_id = c("spd", "kk10", "hyde"),
      climatezone = c("Polar", "Arid", "Cold")
    ) |>
    dplyr::mutate(
      region = "Europe",
      profile_id = stringr::str_c(
        .data[["profile_id"]], "_", .data[["age_window"]]
      ),
      is_estimable = !(
        (.data[["profile_id"]] == "hyde_common_cohort" &
          .data[["climatezone"]] == "Polar") |
          (.data[["profile_id"]] == "kk10_native" &
            .data[["climatezone"]] == "Cold")
      )
    )

  res <-
    select_human_proxy_common_groups(data_status = data_status) |>
    dplyr::arrange(.data[["age_window"]], .data[["climatezone"]])

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c("age_window", "region", "climatezone", "n_runs")
  )
  testthat::expect_identical(
    dplyr::pull(res, "climatezone"),
    c("Arid", "Cold", "Arid", "Polar")
  )
  testthat::expect_true(base::all(dplyr::pull(res, "n_runs") == 3L))
})

testthat::test_that("select_human_proxy_common_groups() handles no groups", {
  data_status <-
    tibble::tibble(
      age_window = "native",
      profile_id = c("a", "b"),
      region = "Europe",
      climatezone = c("Polar", "Arid"),
      is_estimable = TRUE
    )

  res <-
    select_human_proxy_common_groups(data_status = data_status)

  testthat::expect_identical(base::nrow(res), 0L)
})

testthat::test_that("select_human_proxy_common_groups() validates input", {
  testthat::expect_error(
    select_human_proxy_common_groups(
      data_status = tibble::tibble(age_window = "native")
    ),
    regexp = "data_status"
  )
  testthat::expect_error(
    select_human_proxy_common_groups(
      data_status = tibble::tibble(
        age_window = "native", profile_id = "a", region = "Europe",
        climatezone = "Polar", is_estimable = NA
      )
    ),
    regexp = "is_estimable"
  )
})
