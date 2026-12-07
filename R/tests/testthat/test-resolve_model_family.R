testthat::test_that("resolve_model_family() returns known families", {
  testthat::skip_if_not_installed("brms")

  result <- resolve_model_family("student_identity")

  testthat::expect_true(inherits(result, "family"))
  testthat::expect_identical(result[["family"]], "student")
  testthat::expect_identical(result[["link"]], "identity")

  result_gamma <- resolve_model_family("gamma_log")
  result_beta <- resolve_model_family("zero_one_inflated_beta_logit")

  testthat::expect_identical(result_gamma[["family"]], "gamma")
  testthat::expect_identical(result_gamma[["link"]], "log")
  testthat::expect_identical(
    result_beta[["family"]],
    "zero_one_inflated_beta"
  )
  testthat::expect_identical(result_beta[["link"]], "logit")
})

testthat::test_that("resolve_model_family() rejects unknown keys", {
  testthat::skip_if_not_installed("brms")

  testthat::expect_error(
    resolve_model_family("not_a_family"),
    regexp = "Unknown"
  )
})

testthat::test_that("resolve_model_family() resolves zero-by-age families", {
  testthat::skip_if_not_installed("brms")

  result_beta <-
    resolve_model_family("zero_inflated_beta_logit_zero_by_age")

  result_hurdle <-
    resolve_model_family("hurdle_gamma_log_zero_by_age")

  testthat::expect_identical(result_beta[["family"]], "zero_inflated_beta")
  testthat::expect_identical(result_beta[["link"]], "logit")
  testthat::expect_identical(result_hurdle[["family"]], "hurdle_gamma")
  testthat::expect_identical(result_hurdle[["link"]], "log")
})

testthat::test_that("resolve_model_family() resolves the pooled zero part", {
  testthat::skip_if_not_installed("brms")

  result <-
    resolve_model_family("zero_inflated_beta_logit_zero_by_age_pooled")

  testthat::expect_identical(result[["family"]], "zero_inflated_beta")
  testthat::expect_identical(result[["link"]], "logit")
})
