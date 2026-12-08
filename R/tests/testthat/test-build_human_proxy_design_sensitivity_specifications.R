testthat::test_that("build_human_proxy_design_sensitivity_specifications()", {
  data_profiles <-
    tibble::tibble(
      profile_id = c("sens_spd", "sens_kk10_slice"),
      analytical_unit = c("within_dataset", "time_slice"),
      human_proxy = c("spd", "kk10"),
      human_predictor_specification = c(
        "sqrt_spd__proxy_rank_within_unit",
        "kk10_land_use_fraction__hyde_layer_ages"
      ),
      proxy_support = "spd_buffer",
      age_window = c("common_cohort", "native")
    )

  res <-
    build_human_proxy_design_sensitivity_specifications(
      data_profiles = data_profiles,
      data_reference_specifications =
        build_design_sensitivity_reference_fixture(),
      design_variants = c("proxy_rank_within_unit", "hyde_layer_ages"),
      slice_sets = c(common_cohort = "common_set", native = "all_set")
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(base::nrow(res), 2L)
  testthat::expect_equal(
    dplyr::pull(res, "model_id"),
    c("sens_spd", "sens_kk10_slice")
  )
  testthat::expect_equal(
    dplyr::pull(res, "reference_model_id"),
    c("ref_spd_common", "ref_kk10_slice")
  )
  testthat::expect_equal(
    dplyr::pull(res, "design_variant"),
    c("proxy_rank_within_unit", "hyde_layer_ages")
  )
  testthat::expect_equal(
    dplyr::pull(res, "window_id"),
    c(
      "proxy_rank_within_unit__common_2000_8000",
      "hyde_layer_ages__native_500_8000"
    )
  )
  testthat::expect_equal(
    dplyr::pull(res, "slice_set"),
    c("proxy_rank_within_unit__common_set", "hyde_layer_ages__all_set")
  )
  testthat::expect_equal(
    dplyr::pull(res, "reference_slice_set"),
    c("common_set", "all_set")
  )
  testthat::expect_equal(dplyr::pull(res, "human_candidates")[[2]], "kk10__b")
  testthat::expect_true(
    base::all(
      c(
        "model_label", "human_preference", "exploratory", "analytical_unit",
        "human_proxy", "proxy_support", "age_window", "reference_window_id",
        "age_min_bp", "age_max_bp"
      ) %in% base::names(res)
    )
  )
})

testthat::test_that("design-sensitivity specifications reject bad profiles", {
  data_reference <-
    build_design_sensitivity_reference_fixture()

  data_unknown <-
    tibble::tibble(
      profile_id = "p",
      analytical_unit = "within_dataset",
      human_proxy = "spd",
      human_predictor_specification = "sqrt_spd__unknown_variant",
      proxy_support = "spd_buffer",
      age_window = "common_cohort"
    )

  data_unmatched <-
    data_unknown |>
    dplyr::mutate(
      human_predictor_specification = "sqrt_spd__proxy_rank_within_unit",
      age_window = "native"
    )

  data_no_separator <-
    data_unknown |>
    dplyr::mutate(human_predictor_specification = "sqrt_spd")

  vec_sets <-
    c(common_cohort = "common_set", native = "all_set")

  testthat::expect_error(
    build_human_proxy_design_sensitivity_specifications(
      data_unknown, data_reference, "proxy_rank_within_unit", vec_sets
    ),
    regexp = "variant"
  )

  testthat::expect_error(
    build_human_proxy_design_sensitivity_specifications(
      data_unmatched, data_reference, "proxy_rank_within_unit", vec_sets
    ),
    regexp = "reference"
  )

  testthat::expect_error(
    build_human_proxy_design_sensitivity_specifications(
      data_no_separator, data_reference, "proxy_rank_within_unit", vec_sets
    ),
    regexp = "variant"
  )

  testthat::expect_error(
    build_human_proxy_design_sensitivity_specifications(
      data_unknown, data_reference, "proxy_rank_within_unit", "common_set"
    ),
    regexp = "Design-sensitivity specification inputs"
  )
})
