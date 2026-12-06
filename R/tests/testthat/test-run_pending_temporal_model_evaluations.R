testthat::test_that("evaluation runner skips when nothing is pending", {
  path_config <-
    tempfile()

  path_models <-
    tempfile()

  dir.create(path_config)

  dir.create(path_models)

  path_config <-
    normalizePath(path_config, winslash = "/", mustWork = TRUE)

  path_models <-
    normalizePath(path_models, winslash = "/", mustWork = TRUE)

  RUtilpol::save_latest_file(
    object_to_save = tibble::tibble(
      model_id = "model_a",
      is_model_eligible = TRUE,
      need_to_be_evaluated = FALSE
    ),
    file_name = "general_model_config_table",
    dir = path_config,
    prefered_format = "csv",
    verbose = FALSE
  )

  result <-
    run_pending_temporal_model_evaluations(
      config_dir = path_config,
      model_dir = path_models,
      path_history = tempfile(),
      verbose = FALSE
    )

  testthat::expect_equal(nrow(result), 0L)
})

testthat::test_that("evaluation runner passes the divergence tolerance", {
  path_config <-
    base::tempfile()

  path_models <-
    base::tempfile()

  base::dir.create(path_config)

  base::dir.create(path_models)

  path_config_normalised <-
    base::normalizePath(path_config, winslash = "/", mustWork = TRUE)

  path_models_normalised <-
    base::normalizePath(path_models, winslash = "/", mustWork = TRUE)

  RUtilpol::save_latest_file(
    object_to_save = tibble::tibble(
      model_id = "model_a",
      is_model_eligible = TRUE,
      need_to_be_evaluated = TRUE
    ),
    file_name = "general_model_config_table",
    dir = path_config_normalised,
    prefered_format = "csv",
    verbose = FALSE
  )

  list_calls <-
    list()

  rlang::local_bindings(
    evaluate_configured_temporal_model = function(model_id, ...) {
      list_calls[[model_id]] <<-
        base::list(...)[c(
          "max_divergent_transitions",
          "tolerate_max_treedepth"
        )]

      base::invisible(NULL)
    },
    .env = base::globalenv()
  )

  result <-
    run_pending_temporal_model_evaluations(
      config_dir = path_config_normalised,
      model_dir = path_models_normalised,
      path_history = base::tempfile(),
      max_divergent_transitions = 5,
      tolerate_max_treedepth = TRUE,
      verbose = FALSE
    )

  testthat::expect_identical(dplyr::pull(result, model_id), "model_a")
  testthat::expect_identical(
    list_calls[["model_a"]][["max_divergent_transitions"]],
    5
  )
  testthat::expect_true(list_calls[["model_a"]][["tolerate_max_treedepth"]])
})
