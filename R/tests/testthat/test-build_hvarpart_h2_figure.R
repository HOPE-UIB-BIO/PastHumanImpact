testthat::test_that("H2 composite builder validates its inputs", {
  testthat::expect_error(
    build_hvarpart_h2_figure(
      output_h2 = tibble::tibble(),
      data_meta = tibble::tibble(),
      summary_zero_truncated = tibble::tibble(),
      summary_signed = tibble::tibble()
    ),
    "inputs or required packages"
  )
})

testthat::test_that("H2 composite builder validates the human predictor", {
  testthat::expect_error(
    build_hvarpart_h2_figure(
      output_h2 = tibble::tibble(),
      data_meta = tibble::tibble(),
      summary_zero_truncated = tibble::tibble(),
      summary_signed = tibble::tibble(),
      human_predictor = c("spd", "kk10")
    ),
    "human_predictor"
  )

  testthat::expect_error(
    build_hvarpart_h2_figure(
      output_h2 = tibble::tibble(),
      data_meta = tibble::tibble(),
      summary_zero_truncated = tibble::tibble(),
      summary_signed = tibble::tibble(),
      empty_positions = 0
    ),
    "empty_positions"
  )
})

testthat::test_that("H2 composite builder accepts another human proxy", {
  # Valid new arguments reach the check of the other inputs.
  testthat::expect_error(
    build_hvarpart_h2_figure(
      output_h2 = tibble::tibble(),
      data_meta = tibble::tibble(),
      summary_zero_truncated = tibble::tibble(),
      summary_signed = tibble::tibble(),
      human_predictor = "kk10",
      empty_positions = c(5L, 8L)
    ),
    "inputs or required packages"
  )
})
