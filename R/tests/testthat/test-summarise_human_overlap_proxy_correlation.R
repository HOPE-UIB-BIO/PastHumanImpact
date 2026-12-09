testthat::test_that("summarise_human_overlap_proxy_correlation() summarises", {
  list_fixture <-
    build_overlap_run_results_fixture()

  res <-
    summarise_human_overlap_proxy_correlation(
      list_overlap_results = list_fixture[["results"]],
      data_meta = list_fixture[["meta"]]
    )

  testthat::expect_named(
    res,
    c(
      "profile_id", "region", "n_units", "n_defined", "median", "lwr_50",
      "upr_50"
    )
  )

  data_record_all <-
    res |>
    dplyr::filter(
      .data[["profile_id"]] == "rec_ov",
      .data[["region"]] == "all"
    )

  testthat::expect_identical(dplyr::pull(data_record_all, "n_units"), 3L)

  testthat::expect_identical(dplyr::pull(data_record_all, "n_defined"), 2L)

  testthat::expect_equal(dplyr::pull(data_record_all, "median"), 0.3)

  data_slice_europe <-
    res |>
    dplyr::filter(
      .data[["profile_id"]] == "slice_ov",
      .data[["region"]] == "Europe"
    )

  testthat::expect_equal(dplyr::pull(data_slice_europe, "median"), 0.7)

  data_record_asia <-
    res |>
    dplyr::filter(
      .data[["profile_id"]] == "rec_ov",
      .data[["region"]] == "Asia"
    )

  testthat::expect_true(base::is.na(dplyr::pull(data_record_asia, "median")))
})

testthat::test_that("summarise_human_overlap_proxy_correlation() checks", {
  list_fixture <-
    build_overlap_run_results_fixture()

  testthat::expect_error(
    summarise_human_overlap_proxy_correlation(
      list_overlap_results = list_fixture[["results"]],
      data_meta = dplyr::select(list_fixture[["meta"]], -"region")
    ),
    "correlation-summary inputs"
  )
})
