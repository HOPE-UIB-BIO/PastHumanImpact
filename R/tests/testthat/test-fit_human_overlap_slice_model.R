testthat::test_that("fit_human_overlap_slice_model() fits an estimable unit", {
  set.seed(900723)

  data_unit <-
    build_human_overlap_fixture(n_rows = 40L, with_coordinates = TRUE)

  res <-
    fit_human_overlap_slice_model(
      data_group = data_unit,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = c("clim_a", "clim_b")
      ),
      permutations = 99L
    )

  testthat::expect_named(
    res,
    c(
      "status", "n_samples", "design_rank", "selection_status",
      "n_selected_dbmem", "selected_dbmem", "overlap_hvarpart",
      "total_adjusted_r_squared"
    )
  )

  testthat::expect_true(
    res[["status"]] %in%
      c("spatial_model_estimated", "no_spatial_terms_selected")
  )

  testthat::expect_equal(res[["n_samples"]], 40L)

  testthat::expect_equal(
    res[["n_selected_dbmem"]],
    base::length(res[["selected_dbmem"]])
  )

  data_fractions <-
    summarise_hvarpart_commonality_fractions(
      data_fits = tibble::tibble(
        unit = "a",
        result = base::list(res)
      ),
      id_columns = "unit",
      fit_element = "overlap_hvarpart"
    )

  n_groups_expected <-
    dplyr::if_else(res[["n_selected_dbmem"]] > 0L, 4L, 3L)

  testthat::expect_equal(
    base::nrow(data_fractions),
    2L^n_groups_expected - 1L
  )

  testthat::expect_equal(
    base::sum(dplyr::pull(data_fractions, "fraction")),
    res[["total_adjusted_r_squared"]],
    tolerance = 1e-3
  )
})

testthat::test_that("fit_human_overlap_slice_model() uses selected dbMEMs", {
  set.seed(900723)

  data_unit <-
    build_human_overlap_fixture(n_rows = 60L, with_coordinates = TRUE) |>
    dplyr::mutate(
      y_1 = .data[["long"]] / 5 + stats::rnorm(60L, sd = 0.2),
      y_2 = .data[["lat"]] / 5 + stats::rnorm(60L, sd = 0.2)
    )

  res <-
    fit_human_overlap_slice_model(
      data_group = data_unit,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = "clim_a"
      ),
      permutations = 99L
    )

  testthat::expect_identical(res[["status"]], "spatial_model_estimated")

  testthat::expect_true(res[["n_selected_dbmem"]] > 0L)

  testthat::expect_true(
    base::all(stringr::str_detect(res[["selected_dbmem"]], "^dbmem_"))
  )
})

testthat::test_that("fit_human_overlap_slice_model() reports unfit units", {
  set.seed(900723)

  list_predictors <-
    list(
      demography = "demography",
      land_use = "land_use",
      climate = c("clim_a", "clim_b")
    )

  data_constant <-
    build_human_overlap_fixture(
      n_rows = 40L,
      land_use_mode = "constant",
      with_coordinates = TRUE
    )

  data_linear <-
    build_human_overlap_fixture(
      n_rows = 40L,
      land_use_mode = "linear",
      with_coordinates = TRUE
    )

  data_small <-
    build_human_overlap_fixture(n_rows = 6L, with_coordinates = TRUE)

  testthat::expect_identical(
    fit_human_overlap_slice_model(
      data_group = data_constant,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list_predictors,
      permutations = 99L
    )[["status"]],
    "missing_predictor_group"
  )

  res_linear <-
    fit_human_overlap_slice_model(
      data_group = data_linear,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list_predictors,
      permutations = 99L
    )

  testthat::expect_identical(res_linear[["status"]], "rank_deficient")

  testthat::expect_null(res_linear[["overlap_hvarpart"]])

  testthat::expect_identical(
    fit_human_overlap_slice_model(
      data_group = data_small,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list_predictors,
      permutations = 99L
    )[["status"]],
    "insufficient_rows"
  )
})

testthat::test_that("fit_human_overlap_slice_model() validates inputs", {
  set.seed(900723)

  data_unit <-
    build_human_overlap_fixture(n_rows = 30L, with_coordinates = TRUE)

  testthat::expect_error(
    fit_human_overlap_slice_model(
      data_group = data_unit,
      response_vars = c("y_1", "y_2"),
      predictor_vars = list(human = "demography", climate = "clim_a")
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    fit_human_overlap_slice_model(
      data_group = dplyr::select(data_unit, -"long"),
      response_vars = c("y_1", "y_2"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = "clim_a"
      )
    ),
    regexp = "contract"
  )
})
