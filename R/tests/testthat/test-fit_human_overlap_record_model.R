testthat::test_that("fit_human_overlap_record_model() fits a valid record", {
  set.seed(900723)

  data_record <-
    build_human_overlap_fixture(n_rows = 13L)

  res <-
    fit_human_overlap_record_model(
      data_dataset = data_record,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = c("clim_a", "clim_b")
      )
    )

  testthat::expect_named(
    res,
    c(
      "status", "n_samples", "n_unique_ages", "design_rank", "residual_df",
      "overlap_hvarpart", "total_adjusted_r_squared"
    )
  )

  testthat::expect_identical(res[["status"]], "estimated")

  testthat::expect_equal(res[["n_samples"]], 13L)

  testthat::expect_equal(res[["design_rank"]], 6L)

  testthat::expect_equal(res[["residual_df"]], 7L)

  data_fractions <-
    summarise_hvarpart_commonality_fractions(
      data_fits = tibble::tibble(
        dataset_id = "a",
        result = base::list(res)
      ),
      id_columns = "dataset_id",
      fit_element = "overlap_hvarpart"
    )

  testthat::expect_equal(base::nrow(data_fractions), 15L)

  testthat::expect_setequal(
    data_fractions |>
      dplyr::filter(.data[["n_groups"]] == 1L) |>
      dplyr::pull("groups"),
    c("demography", "land_use", "climate", "time")
  )

  testthat::expect_equal(
    base::sum(dplyr::pull(data_fractions, "fraction")),
    res[["total_adjusted_r_squared"]],
    tolerance = 1e-3
  )
})

testthat::test_that("fit_human_overlap_record_model() flags collinearity", {
  set.seed(900723)

  data_record <-
    build_human_overlap_fixture(n_rows = 13L, land_use_mode = "linear")

  res <-
    fit_human_overlap_record_model(
      data_dataset = data_record,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = c("clim_a", "clim_b")
      )
    )

  testthat::expect_identical(res[["status"]], "rank_deficient")

  testthat::expect_null(res[["overlap_hvarpart"]])

  testthat::expect_true(base::is.na(res[["total_adjusted_r_squared"]]))
})

testthat::test_that("fit_human_overlap_record_model() applies the df minimum", {
  set.seed(900723)

  data_record <-
    build_human_overlap_fixture(n_rows = 10L)

  res_five <-
    fit_human_overlap_record_model(
      data_dataset = data_record,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = c("clim_a", "clim_b")
      ),
      min_residual_df = 5L
    )

  res_four <-
    fit_human_overlap_record_model(
      data_dataset = data_record,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = c("clim_a", "clim_b")
      ),
      min_residual_df = 4L
    )

  testthat::expect_identical(res_five[["status"]], "insufficient_residual_df")

  testthat::expect_equal(res_five[["residual_df"]], 4L)

  testthat::expect_identical(res_four[["status"]], "estimated")
})

testthat::test_that("fit_human_overlap_record_model() needs both proxies", {
  set.seed(900723)

  data_record <-
    build_human_overlap_fixture(n_rows = 13L, land_use_mode = "constant")

  res <-
    fit_human_overlap_record_model(
      data_dataset = data_record,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = c("clim_a", "clim_b")
      )
    )

  testthat::expect_identical(res[["status"]], "missing_predictor_group")

  testthat::expect_null(res[["overlap_hvarpart"]])
})

testthat::test_that("fit_human_overlap_record_model() checks ages", {
  set.seed(900723)

  data_repeated <-
    build_human_overlap_fixture(n_rows = 13L) |>
    dplyr::mutate(age = base::rep(c(1000, 2000), length.out = 13L))

  data_short <-
    build_human_overlap_fixture(n_rows = 8L)

  list_predictors <-
    list(
      demography = "demography",
      land_use = "land_use",
      climate = "clim_a"
    )

  testthat::expect_identical(
    fit_human_overlap_record_model(
      data_dataset = data_repeated,
      response_vars = c("y_1", "y_2"),
      predictor_vars = list_predictors
    )[["status"]],
    "repeated_ages"
  )

  testthat::expect_identical(
    fit_human_overlap_record_model(
      data_dataset = data_short,
      response_vars = c("y_1", "y_2"),
      predictor_vars = list_predictors
    )[["status"]],
    "insufficient_unique_ages"
  )
})

testthat::test_that("fit_human_overlap_record_model() validates groups", {
  set.seed(900723)

  data_record <-
    build_human_overlap_fixture(n_rows = 13L)

  testthat::expect_error(
    fit_human_overlap_record_model(
      data_dataset = data_record,
      response_vars = c("y_1", "y_2"),
      predictor_vars = list(human = "demography", climate = "clim_a")
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    fit_human_overlap_record_model(
      data_dataset = "not a data frame",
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
