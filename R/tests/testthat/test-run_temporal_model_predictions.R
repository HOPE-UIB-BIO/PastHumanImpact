testthat::test_that("prediction runner blocks pending fits", {
  path_config <-
    tempfile()

  path_models <-
    tempfile()

  path_predictions <-
    tempfile()

  dir.create(path_config)

  dir.create(path_models)

  dir.create(path_predictions)

  path_config <-
    normalizePath(path_config, winslash = "/", mustWork = TRUE)

  path_models <-
    normalizePath(path_models, winslash = "/", mustWork = TRUE)

  path_predictions <-
    normalizePath(
      path_predictions,
      winslash = "/",
      mustWork = TRUE
    )

  RUtilpol::save_latest_file(
    object_to_save = tibble::tibble(
      model_id = "model_a",
      is_model_eligible = TRUE,
      need_to_run = TRUE,
      need_to_be_evaluated = FALSE
    ),
    file_name = "general_model_config_table",
    dir = path_config,
    prefered_format = "csv",
    verbose = FALSE
  )

  testthat::expect_error(
    run_temporal_model_predictions(
      data_source = tibble::tibble(),
      config_dir = path_config,
      model_dir = path_models,
      prediction_dir = path_predictions,
      verbose = FALSE
    ),
    regexp = "pass evaluation"
  )
})

testthat::test_that("prediction runner predicts accepted failing models", {
  path_config <-
    base::normalizePath(
      base::tempfile(),
      winslash = "/",
      mustWork = FALSE
    )
  path_models <-
    base::tempfile()
  path_predictions <-
    base::tempfile()

  base::dir.create(path_config)
  base::dir.create(path_models)
  base::dir.create(path_predictions)

  RUtilpol::save_latest_file(
    object_to_save = tibble::tibble(
      model_id = c("model_a", "model_b", "model_c"),
      is_model_eligible = c(TRUE, TRUE, FALSE),
      need_to_run = c(TRUE, FALSE, FALSE),
      need_to_be_evaluated = FALSE
    ),
    file_name = "general_model_config_table",
    dir = path_config,
    prefered_format = "csv",
    verbose = FALSE
  )

  vec_called <-
    character(0)
  vec_accepted <-
    logical(0)

  rlang::local_bindings(
    predict_configured_temporal_model = function(
      model_id,
      ...,
      accept_failed_evaluation = FALSE
    ) {
      vec_called <<- c(vec_called, model_id)
      vec_accepted <<- c(vec_accepted, accept_failed_evaluation)

      res <-
        tibble::tibble(model_id = model_id, value = 1)

      return(res)
    },
    .env = base::globalenv()
  )

  result <-
    run_temporal_model_predictions(
      data_source = tibble::tibble(),
      config_dir = path_config,
      model_dir = path_models,
      prediction_dir = path_predictions,
      accepted_model_ids = "model_a",
      verbose = FALSE
    )

  testthat::expect_identical(vec_called, c("model_a", "model_b"))
  testthat::expect_identical(vec_accepted, c(TRUE, FALSE))
  testthat::expect_identical(
    dplyr::pull(result, model_id),
    c("model_a", "model_b")
  )
  testthat::expect_identical(
    dplyr::pull(result, is_evaluation_failure_accepted),
    c(TRUE, FALSE)
  )

  testthat::expect_error(
    run_temporal_model_predictions(
      data_source = tibble::tibble(),
      config_dir = path_config,
      model_dir = path_models,
      prediction_dir = path_predictions,
      accepted_model_ids = c("model_a", "model_b"),
      verbose = FALSE
    ),
    regexp = "must name eligible models that failed evaluation: model_b"
  )

  testthat::expect_error(
    run_temporal_model_predictions(
      data_source = tibble::tibble(),
      config_dir = path_config,
      model_dir = path_models,
      prediction_dir = path_predictions,
      accepted_model_ids = c("model_a", "model_x"),
      verbose = FALSE
    ),
    regexp = "must name eligible models that failed evaluation: model_x"
  )

  testthat::expect_error(
    run_temporal_model_predictions(
      data_source = tibble::tibble(),
      config_dir = path_config,
      model_dir = path_models,
      prediction_dir = path_predictions,
      accepted_model_ids = NA_character_,
      verbose = FALSE
    ),
    regexp = "must be a character vector of unique"
  )
})
