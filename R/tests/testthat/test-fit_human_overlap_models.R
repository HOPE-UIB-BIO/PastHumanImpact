testthat::test_that("fit_human_overlap_models() fits eligible designs", {
  set.seed(900723)

  data_record <-
    build_human_overlap_fixture(n_rows = 13L)

  list_predictors <-
    list(
      demography = "demography",
      land_use = "land_use",
      climate = c("clim_a", "clim_b")
    )

  data_designs <-
    tibble::tibble(
      dataset_id = c("a", "b"),
      selection_status = c(
        "eligible_for_design_check",
        "missing_human_predictor"
      ),
      climate_set = c("clim_a+clim_b", "clim_a+clim_b"),
      data_merge = base::list(data_record, data_record[1:5, ]),
      predictor_vars = base::list(list_predictors, list_predictors),
      selection_audit = base::list(tibble::tibble(), tibble::tibble())
    )

  res <-
    fit_human_overlap_models(
      data_designs = data_designs,
      response_vars = c("y_1", "y_2", "y_3"),
      unit_columns = "dataset_id",
      model_fitter = fit_human_overlap_record_model
    )

  testthat::expect_equal(base::nrow(res), 2L)

  testthat::expect_false("data_merge" %in% base::colnames(res))

  testthat::expect_false("selection_audit" %in% base::colnames(res))

  testthat::expect_true(
    base::all(
      c(
        "status", "n_samples", "n_unique_ages", "design_rank",
        "residual_df", "n_selected_dbmem", "total_adjusted_r_squared",
        "error_message", "result"
      ) %in%
        base::colnames(res)
    )
  )

  testthat::expect_identical(
    dplyr::pull(res, "status"),
    c("estimated", "missing_human_predictor")
  )

  testthat::expect_identical(
    dplyr::pull(res, "n_samples"),
    c(13L, 5L)
  )

  testthat::expect_true(
    base::is.finite(dplyr::pull(res, "total_adjusted_r_squared")[1])
  )

  testthat::expect_true(
    base::is.na(dplyr::pull(res, "n_selected_dbmem")[1])
  )

  testthat::expect_true(
    base::all(base::is.na(dplyr::pull(res, "error_message")))
  )
})

testthat::test_that("fit_human_overlap_models() catches fitter errors", {
  data_designs <-
    tibble::tibble(
      unit = "a",
      selection_status = "eligible_for_design_check",
      data_merge = base::list(tibble::tibble(x = 1:3)),
      predictor_vars = base::list(list(demography = "x"))
    )

  fitter_failing <- function(
    data_unit,
    response_vars,
    predictor_vars
  ) {
    cli::cli_abort("synthetic failure")
  }

  res <-
    fit_human_overlap_models(
      data_designs = data_designs,
      response_vars = "y",
      unit_columns = "unit",
      model_fitter = fitter_failing
    )

  testthat::expect_identical(dplyr::pull(res, "status"), "model_error")

  testthat::expect_match(
    dplyr::pull(res, "error_message"),
    "synthetic failure"
  )
})

testthat::test_that("fit_human_overlap_models() passes seeds and arguments", {
  data_designs <-
    tibble::tibble(
      unit = c("a", "b"),
      selection_status = "eligible_for_design_check",
      data_merge = base::list(
        tibble::tibble(x = 1:3),
        tibble::tibble(x = 1:4)
      ),
      predictor_vars = base::list(list(d = "x"), list(d = "x"))
    )

  fitter_echo <- function(
    data_unit,
    response_vars,
    predictor_vars,
    seed,
    extra_value
  ) {
    list(
      status = "estimated",
      n_samples = base::nrow(data_unit),
      residual_df = base::as.integer(seed),
      design_rank = base::as.integer(extra_value)
    )
  }

  res <-
    fit_human_overlap_models(
      data_designs = data_designs,
      response_vars = "y",
      unit_columns = "unit",
      model_fitter = fitter_echo,
      seed = 100L,
      extra_value = 7L
    )

  testthat::expect_identical(dplyr::pull(res, "residual_df"), c(101L, 102L))

  testthat::expect_identical(dplyr::pull(res, "design_rank"), c(7L, 7L))

  testthat::expect_identical(dplyr::pull(res, "n_samples"), c(3L, 4L))

  testthat::expect_true(
    base::all(base::is.na(dplyr::pull(res, "total_adjusted_r_squared")))
  )
})

testthat::test_that("fit_human_overlap_models() validates inputs", {
  data_designs <-
    tibble::tibble(
      unit = "a",
      selection_status = "eligible_for_design_check",
      data_merge = base::list(tibble::tibble(x = 1:3)),
      predictor_vars = base::list(list(d = "x"))
    )

  testthat::expect_error(
    fit_human_overlap_models(
      data_designs = dplyr::select(data_designs, -"predictor_vars"),
      response_vars = "y",
      unit_columns = "unit",
      model_fitter = base::identity
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    fit_human_overlap_models(
      data_designs = data_designs,
      response_vars = "y",
      unit_columns = "unit",
      model_fitter = "not a function"
    ),
    regexp = "contract"
  )
})

testthat::test_that("fit_human_overlap_models() keeps zero-row designs", {
  data_designs <-
    tibble::tibble(
      unit = base::character(),
      selection_status = base::character(),
      data_merge = base::list(),
      predictor_vars = base::list()
    )

  res <-
    fit_human_overlap_models(
      data_designs = data_designs,
      response_vars = "y",
      unit_columns = "unit",
      model_fitter = fit_human_overlap_record_model
    )

  testthat::expect_equal(base::nrow(res), 0L)

  testthat::expect_true("status" %in% base::colnames(res))
})
