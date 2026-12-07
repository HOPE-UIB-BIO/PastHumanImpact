testthat::test_that("diagnose_accepted_temporal_model() returns one row", {
  path_models <-
    base::tempfile()

  base::dir.create(path_models)

  vec_files <-
    c(
      "model_a__attempt__1__seed__1__x.qs",
      "model_a__attempt__2__seed__2__x.qs",
      "model_b__attempt__1__seed__3__x.qs"
    )

  base::file.create(base::file.path(path_models, vec_files))

  data_config <-
    tibble::tibble(
      model_id = c("model_a", "model_b"),
      model_file_name = c(vec_files[2], vec_files[3]),
      variable = "kk10",
      region = "Europe",
      climatezone = "Polar",
      y_var = "value",
      group_var = "dataset_id",
      need_to_run = c(TRUE, FALSE),
      last_run_divergent_transitions = c(3, 0),
      last_run_rhat_q90 = c(1.2, 1),
      last_run_loo_test_value = c(0.01, 0.2)
    )

  data_temporal_model <-
    tibble::tibble(
      dataset_id = base::rep(c("d1", "d2"), each = 3),
      variable = "kk10",
      region = "Europe",
      climatezone = "Polar",
      age = base::rep(c(500, 1000, 3000), times = 2),
      value = c(0, 0, 0, 0.1, 0.2, 0.3)
    )

  mat_current <-
    base::matrix(
      data = c(0.05, 0.1, 0.15, 0.05, 0.1, 0.15),
      nrow = 2,
      byrow = TRUE,
      dimnames = base::list(NULL, c("500", "1000", "3000"))
    )

  testthat::local_mocked_bindings(
    nuts_params = function(...) {
      tibble::tibble(
        Chain = c(1L, 2L),
        Iteration = c(1L, 1L),
        Parameter = "divergent__",
        Value = c(0, 1)
      )
    },
    .package = "brms"
  )

  rlang::local_bindings(
    load_brms_model_file = function(model_dir, model_file_name, model_id) {
      res <-
        base::structure(
          base::list(file = model_file_name),
          class = "brmsfit"
        )

      return(res)
    },
    prepare_model_prediction_data = function(...) {
      tibble::tibble(dataset_id = "d1", age = c(500, 1000, 3000))
    },
    compute_temporal_model_trend_draws = function(mod, data_new, draw_ids) {
      if (
        base::identical(mod[["file"]], vec_files[1])
      ) {
        return(mat_current * 2)
      }

      return(mat_current)
    },
    .env = base::globalenv()
  )

  res <-
    diagnose_accepted_temporal_model(
      model_id = "model_a",
      data_config = data_config,
      data_temporal_model = data_temporal_model,
      model_dir = path_models,
      common_window = c(2000, 8000),
      native_window = c(500, 8000)
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_identical(base::nrow(res), 1L)
  testthat::expect_identical(dplyr::pull(res, "model_id"), "model_a")
  testthat::expect_true(dplyr::pull(res, "is_evaluation_failed"))
  testthat::expect_identical(dplyr::pull(res, "n_previous_attempts"), 1L)
  testthat::expect_equal(dplyr::pull(res, "min_cor_previous_attempt"), 1)
  testthat::expect_equal(
    dplyr::pull(res, "max_diff_previous_attempt_rel_range"),
    0.15 / 0.1
  )
  testthat::expect_identical(dplyr::pull(res, "n_all_zero_records"), 1L)
  testthat::expect_equal(dplyr::pull(res, "chain_spread_rel_range"), 0)
  testthat::expect_true(
    base::all(c("trend_range", "share_zero_values") %in% base::names(res))
  )
})

testthat::test_that("diagnose_accepted_temporal_model() validates input", {
  testthat::expect_error(
    diagnose_accepted_temporal_model(
      model_id = "model_x",
      data_config = tibble::tibble(model_id = "model_a"),
      data_temporal_model = tibble::tibble(),
      model_dir = base::tempdir(),
      common_window = c(2000, 8000),
      native_window = c(500, 8000)
    ),
    regexp = "model_id"
  )
})
