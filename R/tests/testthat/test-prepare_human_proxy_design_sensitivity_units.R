testthat::test_that("prepare_human_proxy_design_sensitivity_units() ranks", {
  res <-
    prepare_human_proxy_design_sensitivity_units(
      data_units = build_design_sensitivity_units_fixture(),
      id_column = "window_id",
      design_variant = "proxy_rank_within_unit",
      human_columns = "kk10",
      climate_candidates = c("temp", "prec")
    )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_named(res, c("window_id", "dataset_id", "n_samples",
    "data_merge"))
  testthat::expect_equal(
    dplyr::pull(res, "window_id"),
    c("proxy_rank_within_unit__common", "proxy_rank_within_unit__native")
  )
  testthat::expect_equal(
    dplyr::pull(res, "data_merge")[[1]][["kk10"]],
    c(1, 3.5, 2, 3.5)
  )
  testthat::expect_equal(
    dplyr::pull(res, "data_merge")[[2]][["kk10"]],
    c(2, 1, NA)
  )
  testthat::expect_equal(
    dplyr::pull(res, "data_merge")[[1]][["temp"]],
    build_design_sensitivity_units_fixture()[["data_merge"]][[1]][["temp"]]
  )
})

testthat::test_that("prepare_human_proxy_design_sensitivity_units() logs", {
  res <-
    prepare_human_proxy_design_sensitivity_units(
      data_units = build_design_sensitivity_units_fixture(),
      id_column = "window_id",
      design_variant = "proxy_log_half_min_positive",
      human_columns = "kk10",
      climate_candidates = c("temp", "prec"),
      log_offsets = tibble::tibble(column = "kk10", offset = 0.05)
    )

  testthat::expect_equal(
    dplyr::pull(res, "data_merge")[[1]][["kk10"]],
    base::log(c(0.05, 0.25, 0.15, 0.25)),
    tolerance = 1e-8
  )
})

testthat::test_that("prepare_human_proxy_design_sensitivity_units() floors", {
  res <-
    prepare_human_proxy_design_sensitivity_units(
      data_units = build_design_sensitivity_units_fixture(),
      id_column = "window_id",
      design_variant = "proxy_log_hyde_fixed_floor",
      human_columns = "kk10",
      climate_candidates = c("temp", "prec"),
      log_offsets = tibble::tibble(column = "kk10", offset = 1e-4)
    )

  testthat::expect_equal(
    dplyr::pull(res, "window_id"),
    c(
      "proxy_log_hyde_fixed_floor__common",
      "proxy_log_hyde_fixed_floor__native"
    )
  )

  testthat::expect_equal(
    dplyr::pull(res, "data_merge")[[1]][["kk10"]],
    base::log(c(0, 0.2, 0.1, 0.2) + 1e-4),
    tolerance = 1e-8
  )
})

testthat::test_that("prepare_human_proxy_design_sensitivity_units() adds PCs", {
  res <-
    prepare_human_proxy_design_sensitivity_units(
      data_units = build_design_sensitivity_units_fixture(),
      id_column = "window_id",
      design_variant = "climate_principal_components",
      human_columns = "kk10",
      climate_candidates = c("temp", "prec"),
      min_variance_explained = 1
    )

  data_first <-
    dplyr::pull(res, "data_merge")[[1]]

  testthat::expect_true(
    base::all(c("climate_pc_1", "climate_pc_2") %in% base::names(data_first))
  )
  testthat::expect_true(
    base::all(!base::is.na(dplyr::pull(data_first, "climate_pc_2")))
  )
  testthat::expect_equal(
    dplyr::pull(data_first, "kk10"),
    c(0, 0.2, 0.1, 0.2)
  )
})

testthat::test_that("prepare_human_proxy_design_sensitivity_units() thins", {
  res <-
    prepare_human_proxy_design_sensitivity_units(
      data_units = build_design_sensitivity_units_fixture(),
      id_column = "window_id",
      design_variant = "hyde_layer_ages",
      human_columns = "kk10",
      climate_candidates = c("temp", "prec"),
      layer_ages_bp = c(2000, 3000)
    )

  testthat::expect_equal(base::nrow(res), 1L)
  testthat::expect_equal(
    dplyr::pull(res, "window_id"),
    "hyde_layer_ages__common"
  )
  testthat::expect_equal(dplyr::pull(res, "n_samples"), 2L)
  testthat::expect_equal(
    dplyr::pull(res, "data_merge")[[1]][["age"]],
    c(2000, 3000)
  )
})

testthat::test_that("prepare_human_proxy_design_sensitivity_units() slices", {
  data_slices <-
    tibble::tibble(
      slice_set = "all",
      age = c(2000, 2500),
      region = "A",
      n_samples = c(2L, 1L),
      data_merge = list(
        tibble::tibble(dataset_id = c("1", "2"), kk10 = c(0.1, 0.2)),
        tibble::tibble(dataset_id = "1", kk10 = 0.3)
      )
    )

  res <-
    prepare_human_proxy_design_sensitivity_units(
      data_units = data_slices,
      id_column = "slice_set",
      design_variant = "hyde_layer_ages",
      human_columns = "kk10",
      climate_candidates = "temp",
      layer_ages_bp = 2000
    )

  testthat::expect_equal(dplyr::pull(res, "age"), 2000)
  testthat::expect_equal(dplyr::pull(res, "slice_set"), "hyde_layer_ages__all")
  testthat::expect_equal(dplyr::pull(res, "n_samples"), 2L)
  testthat::expect_equal(base::nrow(dplyr::pull(res, "data_merge")[[1]]), 2L)
})

testthat::test_that("prepare_human_proxy_design_sensitivity_units() checks", {
  data_units <-
    build_design_sensitivity_units_fixture()

  testthat::expect_error(
    prepare_human_proxy_design_sensitivity_units(
      data_units, "window_id", "unknown", "kk10", "temp"
    ),
    regexp = "Design-sensitivity unit inputs"
  )

  testthat::expect_error(
    prepare_human_proxy_design_sensitivity_units(
      data_units, "missing_id", "proxy_rank_within_unit", "kk10", "temp"
    ),
    regexp = "Design-sensitivity unit inputs"
  )

  testthat::expect_error(
    prepare_human_proxy_design_sensitivity_units(
      data_units, "window_id", "proxy_log_half_min_positive", "kk10", "temp"
    ),
    regexp = "Design-sensitivity unit inputs"
  )

  testthat::expect_error(
    prepare_human_proxy_design_sensitivity_units(
      data_units, "window_id", "proxy_log_hyde_fixed_floor", "kk10", "temp"
    ),
    regexp = "Design-sensitivity unit inputs"
  )

  testthat::expect_error(
    prepare_human_proxy_design_sensitivity_units(
      data_units, "window_id", "hyde_layer_ages", "kk10", "temp"
    ),
    regexp = "Design-sensitivity unit inputs"
  )
})
