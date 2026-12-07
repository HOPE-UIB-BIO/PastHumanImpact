testthat::test_that("summarise_human_proxy_fit_diagnostics() keeps proxies", {
  vec_diagnostic_columns <-
    c(
      "family_key", "formula_text", "is_model_eligible",
      "ineligibility_reason", "n_records", "seed_attempt", "last_run_date",
      "last_run_seed", "last_run_time", "last_run_rhat_test_pass",
      "last_run_rhat_q90", "last_run_rhat_max", "last_run_neff_ratio_min",
      "last_run_divergent_transitions", "last_run_max_treedepth_transitions",
      "last_run_loo_test_pass", "last_run_loo_test_value", "need_to_run",
      "need_to_be_evaluated", "prediction_written"
    )

  data_config <-
    tibble::tibble(
      model_id = c("m_kk10_b", "m_temp", "m_kk10_a", "m_spd"),
      variable = c("kk10", "temp_annual", "kk10", "sqrt_spd"),
      region = c("Europe", "Europe", "Asia", "Europe"),
      climatezone = "Polar",
      unused_column = 1
    ) |>
    dplyr::bind_cols(
      purrr::map(
        .x = rlang::set_names(vec_diagnostic_columns),
        .f = ~ base::rep(NA, 4)
      ) |>
        tibble::as_tibble()
    )

  res <-
    summarise_human_proxy_fit_diagnostics(
      data_config = data_config,
      proxy_predictors = c(spd = "sqrt_spd", kk10 = "kk10"),
      accepted_model_ids = "m_kk10_b"
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(
    res,
    c(
      "model_id", "variable", "region", "climatezone",
      vec_diagnostic_columns, "is_evaluation_failure_accepted"
    )
  )
  testthat::expect_identical(
    dplyr::pull(res, "model_id"),
    c("m_kk10_a", "m_kk10_b", "m_spd")
  )
  testthat::expect_identical(
    dplyr::pull(res, "is_evaluation_failure_accepted"),
    c(FALSE, TRUE, FALSE)
  )
})

testthat::test_that("summarise_human_proxy_fit_diagnostics() validates", {
  testthat::expect_error(
    summarise_human_proxy_fit_diagnostics(
      data_config = tibble::tibble(model_id = "a"),
      proxy_predictors = c(spd = "sqrt_spd"),
      accepted_model_ids = character(0)
    ),
    regexp = "data_config"
  )

  testthat::expect_error(
    summarise_human_proxy_fit_diagnostics(
      data_config = tibble::tibble(model_id = "a"),
      proxy_predictors = c(spd = "sqrt_spd"),
      accepted_model_ids = NA_character_
    ),
    regexp = "accepted_model_ids"
  )
})
