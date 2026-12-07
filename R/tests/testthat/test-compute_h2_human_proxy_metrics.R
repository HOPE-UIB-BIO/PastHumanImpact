testthat::test_that("compute_h2_human_proxy_metrics() runs every group set", {
  data_status <-
    tidyr::expand_grid(
      profile_id = c("spd_native", "kk10_native"),
      climatezone = c("Polar", "Arid", "Cold")
    ) |>
    dplyr::mutate(
      age_window = "native",
      region = "Europe",
      is_estimable = !(.data[["profile_id"]] == "kk10_native" &
        .data[["climatezone"]] == "Cold"),
      has_accepted_predictor_model = .data[["profile_id"]] == "spd_native" &
        .data[["climatezone"]] == "Arid"
    )

  data_common_groups <-
    tibble::tibble(
      age_window = "native",
      region = "Europe",
      climatezone = c("Polar", "Arid")
    )

  data_importance <-
    data_status |>
    dplyr::select(dplyr::all_of(c("profile_id", "region", "climatezone"))) |>
    tidyr::expand_grid(predictor = c("human", "climate")) |>
    dplyr::mutate(
      individual = base::rep(
        c(0.1, 0.3, 0.2, 0.2, 0.05, 0.4),
        times = 2
      )
    )

  res <-
    compute_h2_human_proxy_metrics(
      data_status = data_status,
      data_common_groups = data_common_groups,
      data_importance = data_importance,
      profile_ids = c("spd_native", "kk10_native"),
      group_sets = c("common_groups", "all_estimable_groups_converged"),
      n_bootstrap = 49L,
      seed = 900723L
    )

  vec_n_units <-
    res[["result"]] |>
    purrr::map_int(
      .f = ~ .x[["metric"]] |>
        dplyr::filter(.data[["profile"]] == "signed") |>
        dplyr::pull("n_units") |>
        base::as.integer()
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(res, c("profile_id", "group_set", "result"))
  testthat::expect_identical(
    dplyr::pull(res, "profile_id"),
    c("spd_native", "spd_native", "kk10_native", "kk10_native")
  )
  testthat::expect_identical(
    dplyr::pull(res, "group_set"),
    base::rep(c("common_groups", "all_estimable_groups_converged"), 2)
  )
  testthat::expect_identical(vec_n_units, c(2L, 2L, 2L, 2L))
  testthat::expect_named(res[["result"]][[1]], c("metric", "units"))
})

testthat::test_that("compute_h2_human_proxy_metrics() validates input", {
  testthat::expect_error(
    compute_h2_human_proxy_metrics(
      data_status = tibble::tibble(),
      data_common_groups = tibble::tibble(),
      data_importance = tibble::tibble(profile_id = "a"),
      profile_ids = "a",
      group_sets = "common_groups",
      n_bootstrap = 49L,
      seed = 900723L
    ),
    regexp = "data_importance"
  )

  testthat::expect_error(
    compute_h2_human_proxy_metrics(
      data_status = tibble::tibble(),
      data_common_groups = tibble::tibble(),
      data_importance = tibble::tibble(
        profile_id = "a",
        region = "Europe",
        climatezone = "Polar",
        predictor = "human",
        individual = 0.1
      ),
      profile_ids = character(0),
      group_sets = "common_groups",
      n_bootstrap = 49L,
      seed = 900723L
    ),
    regexp = "profile_ids"
  )
})
