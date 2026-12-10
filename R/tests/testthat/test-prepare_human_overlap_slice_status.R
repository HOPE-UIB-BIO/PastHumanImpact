testthat::test_that("prepare_human_overlap_slice_status() builds the table", {
  data_fits <-
    tibble::tibble(
      region = c("Europe", "Asia", "Oceania"),
      age = c(2000, 2500, 3000),
      status = c(
        "spatial_model_estimated", "no_spatial_terms_selected",
        "missing_predictor_group"
      ),
      predictor_vars = list(list(), list(), list()),
      result = list(
        list(
          selection_status = "spatial_terms_selected",
          selected_dbmem = c("dbmem_1", "dbmem_3")
        ),
        list(
          selection_status = "no_spatial_terms_selected",
          selected_dbmem = character()
        ),
        NULL
      )
    )

  res <-
    prepare_human_overlap_slice_status(
      data_fits = data_fits,
      profile_id = "slice_ov",
      slice_set = "common_cohort"
    )

  testthat::expect_named(
    res,
    c(
      "profile_id", "region", "age", "status", "slice_set",
      "selection_status_dbmem", "selected_dbmem"
    )
  )

  testthat::expect_identical(
    dplyr::pull(res, "profile_id"),
    base::rep("slice_ov", 3L)
  )

  testthat::expect_identical(
    dplyr::pull(res, "slice_set"),
    base::rep("common_cohort", 3L)
  )

  testthat::expect_identical(
    dplyr::pull(res, "selection_status_dbmem"),
    c("spatial_terms_selected", "no_spatial_terms_selected", NA_character_)
  )

  testthat::expect_identical(
    dplyr::pull(res, "selected_dbmem"),
    c("dbmem_1;dbmem_3", "", "")
  )
})

testthat::test_that("prepare_human_overlap_slice_status() validates inputs", {
  data_fits <-
    tibble::tibble(
      status = "spatial_model_estimated",
      result = list(list())
    )

  testthat::expect_error(
    prepare_human_overlap_slice_status(
      data_fits = data_fits,
      profile_id = "slice_ov",
      slice_set = "common_cohort"
    ),
    regexp = "slice-status inputs"
  )

  testthat::expect_error(
    prepare_human_overlap_slice_status(
      data_fits = dplyr::mutate(data_fits, predictor_vars = list(list())),
      profile_id = c("a", "b"),
      slice_set = "common_cohort"
    ),
    regexp = "slice-status inputs"
  )
})
