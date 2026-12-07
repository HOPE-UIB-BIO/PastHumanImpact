testthat::test_that("evaluate_brms_model() flags missing model for rerun", {
  result <-
    evaluate_brms_model(NA_real_)

  testthat::expect_false(result[["last_run_rhat_test_pass"]])
  testthat::expect_false(result[["last_run_loo_test_pass"]])
  testthat::expect_true(all(is.na(result[["last_run_rhat_q90"]])))
  testthat::expect_true(all(is.na(result[["last_run_neff_ratio_min"]])))
  testthat::expect_true(all(is.na(result[["last_run_divergent_transitions"]])))
  testthat::expect_true(all(is.na(result[["last_run_max_treedepth_transitions"]])))
  testthat::expect_true(result[["need_to_run"]])
})

testthat::test_that("evaluate_brms_model() validates model input", {
  testthat::expect_error(
    evaluate_brms_model(list()),
    regexp = "brms model"
  )
})

testthat::test_that("LOO-only failure does not request a sampler rerun", {
  testthat::local_mocked_bindings(
    loo = function(...) {
      list(diagnostics = list(pareto_k = c(0.8, 0.9)))
    },
    rhat = function(...) c(1.00, 1.01),
    neff_ratio = function(...) c(0.5, 0.6),
    nuts_params = function(...) {
      tibble::tibble(
        Parameter = c("divergent__", "treedepth__"),
        Value = c(0, 5)
      )
    },
    .package = "brms"
  )

  mod <- structure(list(), class = "brmsfit")

  result <-
    evaluate_brms_model(
      mod = mod,
      pareto_k_threshold = 0.7,
      loo_threshold = 0.1,
      max_treedepth_threshold = 10L
    )

  testthat::expect_false(result[["last_run_loo_test_pass"]])
  testthat::expect_false(result[["need_to_run"]])
})

testthat::test_that("evaluate_brms_model() tolerates few divergences", {
  n_divergent <- 3

  vec_pareto_k <-
    c(0.2, 0.3)

  testthat::local_mocked_bindings(
    loo = function(...) {
      list(diagnostics = list(pareto_k = vec_pareto_k))
    },
    rhat = function(...) c(1.00, 1.01),
    neff_ratio = function(...) c(0.5, 0.6),
    nuts_params = function(...) {
      tibble::tibble(
        Parameter = c(
          base::rep("divergent__", times = 10),
          base::rep("treedepth__", times = 10)
        ),
        Value = c(
          base::rep(1, times = n_divergent),
          base::rep(0, times = 10 - n_divergent),
          base::rep(5, times = 10)
        )
      )
    },
    .package = "brms"
  )

  mod <-
    base::structure(list(), class = "brmsfit")

  result_default <-
    evaluate_brms_model(mod = mod)

  result_tolerant <-
    evaluate_brms_model(mod = mod, max_divergent_transitions = 5)

  result_at_limit <-
    evaluate_brms_model(mod = mod, max_divergent_transitions = 3)

  result_below_count <-
    evaluate_brms_model(mod = mod, max_divergent_transitions = 2)

  testthat::expect_identical(
    dplyr::pull(result_default, last_run_divergent_transitions),
    3L
  )
  testthat::expect_true(dplyr::pull(result_default, need_to_run))
  testthat::expect_false(dplyr::pull(result_tolerant, need_to_run))
  testthat::expect_false(dplyr::pull(result_at_limit, need_to_run))
  testthat::expect_true(dplyr::pull(result_below_count, need_to_run))

  vec_pareto_k <-
    c(0.8, 0.9)

  result_loo_failed <-
    evaluate_brms_model(mod = mod, max_divergent_transitions = 5)

  testthat::expect_false(
    dplyr::pull(result_loo_failed, last_run_loo_test_pass)
  )
  testthat::expect_true(dplyr::pull(result_loo_failed, need_to_run))

  vec_pareto_k <-
    c(NA, 0.3)

  result_loo_missing <-
    evaluate_brms_model(mod = mod, max_divergent_transitions = 5)

  testthat::expect_true(
    base::is.na(dplyr::pull(result_loo_missing, last_run_loo_test_pass))
  )
  testthat::expect_true(dplyr::pull(result_loo_missing, need_to_run))
})

testthat::test_that("evaluate_brms_model() keeps other rerun triggers", {
  testthat::local_mocked_bindings(
    loo = function(...) {
      list(diagnostics = list(pareto_k = c(0.2, 0.3)))
    },
    rhat = function(...) c(1.00, 1.50),
    neff_ratio = function(...) c(0.5, 0.6),
    nuts_params = function(...) {
      tibble::tibble(
        Parameter = c("divergent__", "treedepth__"),
        Value = c(0, 10)
      )
    },
    .package = "brms"
  )

  mod <-
    base::structure(list(), class = "brmsfit")

  result_rhat <-
    evaluate_brms_model(
      mod = mod,
      rhat_threshold_quantile = 0.9,
      max_treedepth_threshold = 12L,
      max_divergent_transitions = 5
    )

  result_treedepth <-
    evaluate_brms_model(
      mod = mod,
      rhat_threshold = 2,
      max_treedepth_threshold = 10L,
      max_divergent_transitions = 5
    )

  testthat::expect_true(dplyr::pull(result_rhat, need_to_run))
  testthat::expect_true(dplyr::pull(result_treedepth, need_to_run))
})

testthat::test_that("evaluate_brms_model() can tolerate tree-depth hits", {
  # The mocked brms functions read `vec_rhat`, `vec_pareto_k` and
  #   `data_nuts` when called, so these objects are reassigned on purpose
  #   below to change the diagnostics of the next evaluation.
  vec_rhat <-
    c(1.00, 1.01)

  vec_pareto_k <-
    c(0.2, 0.3)

  data_nuts <-
    tibble::tibble(
      Parameter = c(
        base::rep("divergent__", times = 8),
        base::rep("treedepth__", times = 3)
      ),
      Value = c(1, 1, 1, 0, 0, 0, 0, 0, 12, 12, 8)
    )

  testthat::local_mocked_bindings(
    loo = function(...) {
      list(diagnostics = list(pareto_k = vec_pareto_k))
    },
    rhat = function(...) vec_rhat,
    neff_ratio = function(...) c(0.5, 0.6),
    nuts_params = function(...) data_nuts,
    .package = "brms"
  )

  mod <-
    base::structure(list(), class = "brmsfit")

  # Rhat and LOO pass, 3 divergences, 2 tree-depth hits
  is_rerun_tolerant <-
    evaluate_brms_model(
      mod = mod,
      max_treedepth_threshold = 12L,
      max_divergent_transitions = 5,
      tolerate_max_treedepth = TRUE
    ) |>
    dplyr::pull(need_to_run)

  is_rerun_strict <-
    evaluate_brms_model(
      mod = mod,
      max_treedepth_threshold = 12L,
      max_divergent_transitions = 5,
      tolerate_max_treedepth = FALSE
    ) |>
    dplyr::pull(need_to_run)

  is_rerun_default <-
    evaluate_brms_model(
      mod = mod,
      max_treedepth_threshold = 12L
    ) |>
    dplyr::pull(need_to_run)

  testthat::expect_false(is_rerun_tolerant)
  testthat::expect_true(is_rerun_strict)
  testthat::expect_true(is_rerun_default)

  vec_pareto_k <-
    c(0.9, 0.9)

  is_rerun_loo_fail <-
    evaluate_brms_model(
      mod = mod,
      max_treedepth_threshold = 12L,
      max_divergent_transitions = 5,
      tolerate_max_treedepth = TRUE
    ) |>
    dplyr::pull(need_to_run)

  testthat::expect_true(is_rerun_loo_fail)

  vec_pareto_k <-
    c(0.2, 0.3)

  vec_rhat <-
    c(1.00, 1.50)

  is_rerun_rhat_fail <-
    evaluate_brms_model(
      mod = mod,
      max_treedepth_threshold = 12L,
      max_divergent_transitions = 5,
      tolerate_max_treedepth = TRUE
    ) |>
    dplyr::pull(need_to_run)

  testthat::expect_true(is_rerun_rhat_fail)

  vec_rhat <-
    c(1.00, 1.01)

  data_nuts[["Value"]][4:8] <-
    1

  is_rerun_divergent <-
    evaluate_brms_model(
      mod = mod,
      max_treedepth_threshold = 12L,
      max_divergent_transitions = 5,
      tolerate_max_treedepth = TRUE
    ) |>
    dplyr::pull(need_to_run)

  testthat::expect_true(is_rerun_divergent)
})

testthat::test_that("evaluate_brms_model() validates tree-depth tolerance", {
  mod <-
    base::structure(list(), class = "brmsfit")

  testthat::expect_error(
    evaluate_brms_model(mod = mod, tolerate_max_treedepth = NA),
    regexp = "tolerate_max_treedepth"
  )
  testthat::expect_error(
    evaluate_brms_model(mod = mod, tolerate_max_treedepth = "yes"),
    regexp = "tolerate_max_treedepth"
  )
})

testthat::test_that("evaluate_brms_model() validates the tolerance", {
  mod <-
    base::structure(list(), class = "brmsfit")

  testthat::expect_error(
    evaluate_brms_model(mod = mod, max_divergent_transitions = -1),
    regexp = "max_divergent_transitions"
  )
  testthat::expect_error(
    evaluate_brms_model(mod = mod, max_divergent_transitions = 1.5),
    regexp = "max_divergent_transitions"
  )
  testthat::expect_error(
    evaluate_brms_model(mod = mod, max_divergent_transitions = c(1, 2)),
    regexp = "max_divergent_transitions"
  )
})
