testthat::test_that("prepare_human_overlap_unit_values() flags shared units", {
  list_fixture <-
    build_overlap_run_results_fixture()

  res <-
    prepare_human_overlap_unit_values(
      data_specifications = list_fixture[["specifications"]],
      list_overlap_results = list_fixture[["results"]],
      data_shared_units = list_fixture[["shared_units"]]
    )

  testthat::expect_named(
    res,
    c("profile_id", "region", "age", "human_common", "is_main_shared_unit")
  )

  testthat::expect_identical(
    dplyr::pull(res, "is_main_shared_unit"),
    c(FALSE, TRUE, FALSE)
  )
})

testthat::test_that("prepare_human_overlap_unit_values() checks inputs", {
  list_fixture <-
    build_overlap_run_results_fixture()

  testthat::expect_error(
    prepare_human_overlap_unit_values(
      data_specifications = list_fixture[["specifications"]],
      list_overlap_results = list_fixture[["results"]]["rec_ov"],
      data_shared_units = list_fixture[["shared_units"]]
    ),
    "unit-value inputs"
  )
})
