testthat::test_that("prepare_human_overlap_record_categories() adds sets", {
  list_fixture <-
    build_overlap_run_results_fixture()

  res <-
    prepare_human_overlap_record_categories(
      data_specifications = list_fixture[["specifications"]],
      list_overlap_results = list_fixture[["results"]],
      data_meta = list_fixture[["meta"]],
      data_shared_units = list_fixture[["shared_units"]]
    )

  testthat::expect_named(
    res,
    c(
      "record_set", "profile_id", "dataset_id", "human_common", "region",
      "climatezone"
    )
  )

  testthat::expect_identical(
    dplyr::pull(res, "record_set"),
    c(base::rep("all_estimable", 3L), base::rep("main_shared", 2L))
  )

  testthat::expect_identical(
    dplyr::pull(res, "dataset_id"),
    c("1", "2", "3", "1", "3")
  )

  testthat::expect_identical(
    dplyr::pull(res, "climatezone"),
    c("TMP", "CDS", "TMP", "TMP", "TMP")
  )
})

testthat::test_that("prepare_human_overlap_record_categories() checks", {
  list_fixture <-
    build_overlap_run_results_fixture()

  testthat::expect_error(
    prepare_human_overlap_record_categories(
      data_specifications = list_fixture[["specifications"]],
      list_overlap_results = list_fixture[["results"]],
      data_meta = dplyr::select(list_fixture[["meta"]], -"climatezone"),
      data_shared_units = list_fixture[["shared_units"]]
    ),
    "record-category inputs"
  )
})
