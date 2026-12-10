testthat::test_that("build_human_overlap_slice_result() builds unfit units", {
  res <-
    build_human_overlap_slice_result(
      status = "missing_predictor_group",
      n_samples = 40
    )

  testthat::expect_named(
    res,
    c(
      "status", "n_samples", "design_rank", "selection_status",
      "n_selected_dbmem", "selected_dbmem", "overlap_hvarpart",
      "total_adjusted_r_squared"
    )
  )

  testthat::expect_identical(res[["n_samples"]], 40L)

  testthat::expect_identical(res[["n_selected_dbmem"]], 0L)

  testthat::expect_null(res[["overlap_hvarpart"]])

  testthat::expect_identical(res[["total_adjusted_r_squared"]], NA_real_)
})

testthat::test_that("build_human_overlap_slice_result() keeps a fit", {
  list_fit <-
    list(
      overlap_hvarpart = list(varhp_output = "fitted"),
      total_adjusted_r_squared = 0.4
    )

  res <-
    build_human_overlap_slice_result(
      status = "spatial_model_estimated",
      n_samples = 40L,
      design_rank = 5L,
      selection_status = "spatial_terms_selected",
      selected_dbmem = c("dbmem_1", "dbmem_3"),
      fit_overlap = list_fit
    )

  testthat::expect_identical(res[["n_selected_dbmem"]], 2L)

  testthat::expect_identical(res[["design_rank"]], 5L)

  testthat::expect_identical(
    res[["overlap_hvarpart"]],
    list(varhp_output = "fitted")
  )

  testthat::expect_equal(res[["total_adjusted_r_squared"]], 0.4)
})

testthat::test_that("build_human_overlap_slice_result() validates inputs", {
  testthat::expect_error(
    build_human_overlap_slice_result(
      status = c("a", "b"),
      n_samples = 1L
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    build_human_overlap_slice_result(
      status = "a",
      n_samples = 1L,
      selected_dbmem = 1:2
    ),
    regexp = "contract"
  )
})
