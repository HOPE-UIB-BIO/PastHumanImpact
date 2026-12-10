testthat::test_that("prepare_human_overlap_hvarpart_designs() builds designs", {
  set.seed(900723)

  data_record_a <-
    build_human_overlap_fixture(n_rows = 13L)

  data_record_b <-
    build_human_overlap_fixture(n_rows = 13L, land_use_mode = "constant")

  data_units <-
    tibble::tibble(
      dataset_id = c("a", "b"),
      data_merge = base::list(data_record_a, data_record_b)
    )

  data_climate <-
    tibble::tibble(
      dataset_id = c("b", "a"),
      climate_status = "eligible_for_design_check",
      climate_predictors = base::list("clim_a", c("clim_a", "clim_b")),
      climate_set = c("clim_a", "clim_a+clim_b"),
      selection_error = NA_character_,
      selection_audit = base::list(tibble::tibble(), tibble::tibble())
    )

  res <-
    prepare_human_overlap_hvarpart_designs(
      data_units = data_units,
      data_climate_selection = data_climate,
      unit_columns = "dataset_id",
      demography_column = "demography",
      land_use_column = "land_use"
    )

  testthat::expect_named(
    res,
    c(
      "dataset_id", "selection_status", "selection_error",
      "n_rows_without_human", "climate_set", "data_merge", "predictor_vars",
      "selection_audit"
    )
  )

  testthat::expect_identical(
    dplyr::pull(res, "selection_status"),
    c("eligible_for_design_check", "missing_human_predictor")
  )

  testthat::expect_identical(
    dplyr::pull(res, "predictor_vars")[[1]],
    list(
      demography = "demography",
      land_use = "land_use",
      climate = c("clim_a", "clim_b")
    )
  )

  testthat::expect_identical(
    dplyr::pull(res, "climate_set"),
    c("clim_a+clim_b", "clim_a")
  )

  testthat::expect_identical(
    dplyr::pull(res, "n_rows_without_human"),
    c(0L, 0L)
  )
})

testthat::test_that("prepare_human_overlap_hvarpart_designs() drops rows", {
  set.seed(900723)

  data_unit <-
    build_human_overlap_fixture(n_rows = 12L) |>
    dplyr::mutate(
      demography = dplyr::if_else(
        dplyr::row_number() == 1L,
        NA_real_,
        .data[["demography"]]
      ),
      land_use = dplyr::if_else(
        dplyr::row_number() == 2L,
        NA_real_,
        .data[["land_use"]]
      )
    )

  data_units <-
    tibble::tibble(
      region = "Europe",
      age = 2000,
      data_merge = base::list(data_unit)
    )

  data_climate <-
    tibble::tibble(
      region = "Europe",
      age = 2000,
      climate_status = "eligible_for_design_check",
      climate_predictors = base::list("clim_a"),
      climate_set = "clim_a",
      selection_error = NA_character_,
      selection_audit = base::list(tibble::tibble())
    )

  res_dropped <-
    prepare_human_overlap_hvarpart_designs(
      data_units = data_units,
      data_climate_selection = data_climate,
      unit_columns = c("region", "age"),
      demography_column = "demography",
      land_use_column = "land_use",
      drop_rows_without_human = TRUE
    )

  res_kept <-
    prepare_human_overlap_hvarpart_designs(
      data_units = data_units,
      data_climate_selection = data_climate,
      unit_columns = c("region", "age"),
      demography_column = "demography",
      land_use_column = "land_use"
    )

  testthat::expect_equal(dplyr::pull(res_dropped, "n_rows_without_human"), 2L)

  testthat::expect_equal(
    base::nrow(dplyr::pull(res_dropped, "data_merge")[[1]]),
    10L
  )

  testthat::expect_identical(
    dplyr::pull(res_dropped, "selection_status"),
    "eligible_for_design_check"
  )

  testthat::expect_identical(
    dplyr::pull(res_kept, "selection_status"),
    "missing_human_predictor"
  )
})

testthat::test_that("prepare_human_overlap_hvarpart_designs() flags climate", {
  set.seed(900723)

  data_units <-
    tibble::tibble(
      dataset_id = c("a", "b"),
      data_merge = base::list(
        build_human_overlap_fixture(n_rows = 13L),
        build_human_overlap_fixture(n_rows = 13L)
      )
    )

  data_climate <-
    tibble::tibble(
      dataset_id = c("a", "b"),
      climate_status = c("selection_error", "missing_climate_predictor"),
      climate_predictors = base::list(base::character(), base::character()),
      climate_set = c(NA_character_, ""),
      selection_error = c("collinear failed", NA_character_),
      selection_audit = base::list(tibble::tibble(), tibble::tibble())
    )

  res <-
    prepare_human_overlap_hvarpart_designs(
      data_units = data_units,
      data_climate_selection = data_climate,
      unit_columns = "dataset_id",
      demography_column = "demography",
      land_use_column = "land_use"
    )

  testthat::expect_identical(
    dplyr::pull(res, "selection_status"),
    c("climate_selection_error", "missing_climate_predictor")
  )

  testthat::expect_identical(
    dplyr::pull(res, "selection_error")[1],
    "collinear failed"
  )
})

testthat::test_that("prepare_human_overlap_hvarpart_designs() validates", {
  set.seed(900723)

  data_units <-
    tibble::tibble(
      dataset_id = "a",
      data_merge = base::list(build_human_overlap_fixture(n_rows = 13L))
    )

  data_climate <-
    tibble::tibble(
      dataset_id = "a",
      climate_status = "eligible_for_design_check",
      climate_predictors = base::list("clim_a"),
      climate_set = "clim_a",
      selection_error = NA_character_,
      selection_audit = base::list(tibble::tibble())
    )

  testthat::expect_error(
    prepare_human_overlap_hvarpart_designs(
      data_units = data_units,
      data_climate_selection = data_climate,
      unit_columns = "dataset_id",
      demography_column = "demography",
      land_use_column = "demography"
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    prepare_human_overlap_hvarpart_designs(
      data_units = data_units,
      data_climate_selection = dplyr::mutate(data_climate, dataset_id = "z"),
      unit_columns = "dataset_id",
      demography_column = "demography",
      land_use_column = "land_use"
    ),
    regexp = "climate selection"
  )

  testthat::expect_error(
    prepare_human_overlap_hvarpart_designs(
      data_units = data_units,
      data_climate_selection = data_climate,
      unit_columns = "dataset_id",
      demography_column = "demography",
      land_use_column = "not_a_column"
    ),
    regexp = "proxy column"
  )
})
