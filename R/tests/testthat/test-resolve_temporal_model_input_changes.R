data_config_fixture <-
  tibble::tibble(
    model_id = c(
      "same", "legacy", "changed", "ineligible", "missing_hash", "inactive"
    ),
    analysis = "pap_temporal",
    variable = c("n0", "n1", "roc", "n2", "dcca_axis_1", "old"),
    region = "Europe",
    climatezone = "Arid",
    input_data_hash = c(
      "h_same", "file_hash", "h_old", "h_old", NA, "h_inactive"
    ),
    is_active_model = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
    is_model_eligible = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE),
    need_to_run = FALSE,
    need_to_be_evaluated = FALSE,
    prediction_written = TRUE,
    total_iterations = c(3200, 6400, 19200, 3200, 3200, 3200),
    adapt_delta = c(0.9, 0.95, 0.999, 0.9, 0.9, 0.9)
  )

data_hashes_fixture <-
  tibble::tibble(
    analysis = "pap_temporal",
    variable = c("n0", "n1", "roc", "n2", "dcca_axis_1"),
    region = "Europe",
    climatezone = "Arid",
    input_data_hash = c("h_same", "h_n1", "h_new", "h_new_n2", "h_dcca")
  )

res_fixture <-
  resolve_temporal_model_input_changes(
    data_config = data_config_fixture,
    data_input_hashes = data_hashes_fixture,
    legacy_input_hash = "file_hash",
    verbose = FALSE
  )

testthat::test_that(
  "resolve_temporal_model_input_changes() keeps rows and columns",
  {
    testthat::expect_s3_class(res_fixture, "tbl_df")
    testthat::expect_named(res_fixture, base::names(data_config_fixture))
    testthat::expect_equal(
      dplyr::pull(res_fixture, model_id),
      dplyr::pull(data_config_fixture, model_id)
    )
  }
)

testthat::test_that(
  "resolve_temporal_model_input_changes() leaves unchanged models alone",
  {
    res_same <-
      dplyr::filter(res_fixture, .data[["model_id"]] == "same")

    testthat::expect_equal(dplyr::pull(res_same, input_data_hash), "h_same")
    testthat::expect_false(dplyr::pull(res_same, need_to_run))
    testthat::expect_true(dplyr::pull(res_same, prediction_written))
  }
)

testthat::test_that(
  "resolve_temporal_model_input_changes() migrates legacy file hashes",
  {
    res_legacy <-
      dplyr::filter(res_fixture, .data[["model_id"]] == "legacy")

    testthat::expect_equal(dplyr::pull(res_legacy, input_data_hash), "h_n1")
    testthat::expect_false(dplyr::pull(res_legacy, need_to_run))
    testthat::expect_true(dplyr::pull(res_legacy, prediction_written))
  }
)

testthat::test_that(
  "resolve_temporal_model_input_changes() flags changed eligible models",
  {
    res_changed <-
      dplyr::filter(res_fixture, .data[["model_id"]] == "changed")

    testthat::expect_equal(dplyr::pull(res_changed, input_data_hash), "h_new")
    testthat::expect_true(dplyr::pull(res_changed, need_to_run))
    testthat::expect_false(dplyr::pull(res_changed, need_to_be_evaluated))
    testthat::expect_false(dplyr::pull(res_changed, prediction_written))
    testthat::expect_equal(dplyr::pull(res_changed, total_iterations), 19200)
    testthat::expect_equal(dplyr::pull(res_changed, adapt_delta), 0.999)
  }
)

testthat::test_that(
  "resolve_temporal_model_input_changes() never runs ineligible models",
  {
    res_ineligible <-
      dplyr::filter(res_fixture, .data[["model_id"]] == "ineligible")

    testthat::expect_equal(
      dplyr::pull(res_ineligible, input_data_hash),
      "h_new_n2"
    )
    testthat::expect_false(dplyr::pull(res_ineligible, need_to_run))
    testthat::expect_false(dplyr::pull(res_ineligible, prediction_written))
  }
)

testthat::test_that(
  "resolve_temporal_model_input_changes() treats missing hashes as changed",
  {
    res_missing <-
      dplyr::filter(res_fixture, .data[["model_id"]] == "missing_hash")

    testthat::expect_equal(dplyr::pull(res_missing, input_data_hash), "h_dcca")
    testthat::expect_true(dplyr::pull(res_missing, need_to_run))
  }
)

testthat::test_that(
  "resolve_temporal_model_input_changes() keeps models without input",
  {
    testthat::expect_equal(
      dplyr::filter(res_fixture, .data[["model_id"]] == "inactive"),
      dplyr::filter(data_config_fixture, .data[["model_id"]] == "inactive")
    )
  }
)

testthat::test_that(
  "resolve_temporal_model_input_changes() stops on unchecked active models",
  {
    testthat::expect_error(
      resolve_temporal_model_input_changes(
        data_config = data_config_fixture,
        data_input_hashes = dplyr::filter(
          data_hashes_fixture,
          .data[["variable"]] != "roc"
        ),
        legacy_input_hash = "file_hash",
        verbose = FALSE
      ),
      regexp = "no current input hash"
    )
  }
)

testthat::test_that(
  "resolve_temporal_model_input_changes() validates inputs",
  {
    testthat::expect_error(
      resolve_temporal_model_input_changes(
        data_config = "config",
        data_input_hashes = data_hashes_fixture,
        legacy_input_hash = "file_hash",
        verbose = FALSE
      ),
      regexp = "data frame"
    )
    testthat::expect_error(
      resolve_temporal_model_input_changes(
        data_config = dplyr::select(data_config_fixture, -"need_to_run"),
        data_input_hashes = data_hashes_fixture,
        legacy_input_hash = "file_hash",
        verbose = FALSE
      ),
      regexp = "columns"
    )
    testthat::expect_error(
      resolve_temporal_model_input_changes(
        data_config = data_config_fixture,
        data_input_hashes = dplyr::select(
          data_hashes_fixture,
          -"input_data_hash"
        ),
        legacy_input_hash = "file_hash",
        verbose = FALSE
      ),
      regexp = "columns"
    )
    testthat::expect_error(
      resolve_temporal_model_input_changes(
        data_config = data_config_fixture,
        data_input_hashes = dplyr::bind_rows(
          data_hashes_fixture,
          data_hashes_fixture
        ),
        legacy_input_hash = "file_hash",
        verbose = FALSE
      ),
      regexp = "one row per model"
    )
    testthat::expect_error(
      resolve_temporal_model_input_changes(
        data_config = data_config_fixture,
        data_input_hashes = data_hashes_fixture,
        legacy_input_hash = c("a", "b"),
        verbose = FALSE
      ),
      regexp = "legacy_input_hash"
    )
  }
)

testthat::test_that(
  "resolve_temporal_model_input_changes() reports counts when verbose",
  {
    testthat::expect_message(
      resolve_temporal_model_input_changes(
        data_config = data_config_fixture,
        data_input_hashes = data_hashes_fixture,
        legacy_input_hash = "file_hash",
        verbose = TRUE
      ),
      regexp = "changed"
    )
    testthat::expect_no_message(
      resolve_temporal_model_input_changes(
        data_config = data_config_fixture,
        data_input_hashes = data_hashes_fixture,
        legacy_input_hash = "file_hash",
        verbose = FALSE
      )
    )
  }
)
