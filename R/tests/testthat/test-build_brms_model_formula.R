testthat::test_that("build_brms_model_formula() keeps a single formula", {
  testthat::skip_if_not_installed("brms")

  res <-
    build_brms_model_formula(
      formula_text = "value ~ s(age, k = 8, bs = 'cr')"
    )

  testthat::expect_s3_class(res, "brmsformula")
  testthat::expect_identical(
    base::deparse1(res[["formula"]]),
    "value ~ s(age, k = 8, bs = \"cr\")"
  )
  testthat::expect_length(res[["pforms"]], 0L)
})

testthat::test_that("build_brms_model_formula() adds distributional parts", {
  testthat::skip_if_not_installed("brms")

  res <-
    build_brms_model_formula(
      formula_text = stringr::str_c(
        "value ~ s(age, k = 8, bs = 'cr');",
        "zi ~ s(age, k = 8, bs = 'cr') + (1 | dataset_id)",
        sep = " "
      )
    )

  testthat::expect_s3_class(res, "brmsformula")
  testthat::expect_named(res[["pforms"]], "zi")
  testthat::expect_identical(
    base::deparse1(res[["pforms"]][["zi"]]),
    "zi ~ s(age, k = 8, bs = \"cr\") + (1 | dataset_id)"
  )
})

testthat::test_that("build_brms_model_formula() validates inputs", {
  testthat::expect_error(
    build_brms_model_formula(formula_text = c("a ~ b", "c ~ d")),
    regexp = "formula_text"
  )
  testthat::expect_error(
    build_brms_model_formula(formula_text = NA_character_),
    regexp = "formula_text"
  )
})
