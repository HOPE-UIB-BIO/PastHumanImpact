testthat::test_that("build_zero_part_formula() builds the zero-inflation part", {
  res_beta <-
    build_zero_part_formula(
      family_key = "zero_inflated_beta_logit_zero_by_age",
      x_var = "age_ka_scaled",
      group_var = "dataset_id",
      smooth_basis = "cr",
      sel_k = 8
    )

  testthat::expect_identical(
    res_beta,
    "zi ~ s(age_ka_scaled, k = 8, bs = 'cr') + (1 | dataset_id)"
  )
})

testthat::test_that("build_zero_part_formula() builds the hurdle part", {
  res_hurdle <-
    build_zero_part_formula(
      family_key = "hurdle_gamma_log_zero_by_age",
      x_var = "age",
      group_var = "record",
      smooth_basis = "tp",
      sel_k = 5
    )

  testthat::expect_identical(
    res_hurdle,
    "hu ~ s(age, k = 5, bs = 'tp') + (1 | record)"
  )
})

testthat::test_that("build_zero_part_formula() returns NA for other families", {
  vec_keys <-
    c(
      "hurdle_gamma_log",
      "zero_one_inflated_beta_logit",
      "gaussian_identity"
    )

  res <-
    purrr::map_chr(
      .x = vec_keys,
      .f = ~ build_zero_part_formula(
        family_key = .x,
        x_var = "age_ka_scaled",
        group_var = "dataset_id"
      )
    )

  testthat::expect_identical(res, base::rep(NA_character_, times = 3L))
})

testthat::test_that("build_zero_part_formula() validates inputs", {
  testthat::expect_error(
    build_zero_part_formula(
      family_key = c("a", "b"),
      x_var = "age",
      group_var = "dataset_id"
    ),
    regexp = "family_key"
  )
  testthat::expect_error(
    build_zero_part_formula(
      family_key = "hurdle_gamma_log_zero_by_age",
      x_var = "age",
      group_var = "dataset_id",
      smooth_basis = "xx"
    ),
    regexp = "smooth_basis"
  )
  testthat::expect_error(
    build_zero_part_formula(
      family_key = "hurdle_gamma_log_zero_by_age",
      x_var = "age",
      group_var = "dataset_id",
      sel_k = 0
    ),
    regexp = "sel_k"
  )
  testthat::expect_error(
    build_zero_part_formula(
      family_key = "hurdle_gamma_log_zero_by_age",
      x_var = 1,
      group_var = "dataset_id"
    ),
    regexp = "x_var"
  )
})

testthat::test_that("build_zero_part_formula() pools the zero part", {
  res <-
    build_zero_part_formula(
      family_key = "zero_inflated_beta_logit_zero_by_age_pooled",
      x_var = "age_ka_scaled",
      group_var = "dataset_id",
      smooth_basis = "cr",
      sel_k = 8
    )

  testthat::expect_identical(res, "zi ~ s(age_ka_scaled, k = 8, bs = 'cr')")
})
