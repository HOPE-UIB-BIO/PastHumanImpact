testthat::test_that("diagnose_human_overlap_run_retention() collects runs", {
  list_fixture <-
    build_overlap_run_results_fixture()

  res <-
    diagnose_human_overlap_run_retention(
      data_specifications = list_fixture[["specifications"]],
      list_overlap_results = list_fixture[["results"]],
      list_single_status = list_fixture[["single_status"]],
      data_meta = list_fixture[["meta"]]
    )

  testthat::expect_named(res, c("records", "summary"))

  testthat::expect_identical(
    dplyr::pull(res[["records"]], "profile_id"),
    base::rep("rec_ov", 3L)
  )

  testthat::expect_identical(
    dplyr::pull(res[["records"]], "retention_class"),
    c(
      "estimable_in_all_models", "dropped_by_overlap_model",
      "estimable_only_in_overlap_model"
    )
  )
})

testthat::test_that("diagnose_human_overlap_run_retention() checks runs", {
  list_fixture <-
    build_overlap_run_results_fixture()

  testthat::expect_error(
    diagnose_human_overlap_run_retention(
      data_specifications = list_fixture[["specifications"]],
      list_overlap_results = list_fixture[["results"]],
      list_single_status = list_fixture[["single_status"]]["rec_spd"],
      data_meta = list_fixture[["meta"]]
    ),
    "retention inputs"
  )

  testthat::expect_error(
    diagnose_human_overlap_run_retention(
      data_specifications = list_fixture[["specifications"]],
      list_overlap_results = list_fixture[["results"]]["slice_ov"],
      list_single_status = list_fixture[["single_status"]],
      data_meta = list_fixture[["meta"]]
    ),
    "retention inputs"
  )
})
