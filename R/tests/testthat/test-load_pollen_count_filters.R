testthat::test_that("load_pollen_count_filters() reads a valid registry", {
  path_registry <-
    base::tempfile(fileext = ".csv")

  readr::write_csv(build_pollen_count_filters_fixture(), path_registry)

  res <-
    load_pollen_count_filters(path_registry)

  testthat::expect_s3_class(res, "data.frame")

  testthat::expect_equal(base::nrow(res), 2L)

  testthat::expect_true(
    base::all(
      c(
        "pollen_count_filter_id", "min_n_grains", "target_n_grains",
        "percentage_samples", "maximum_age_extrapolation", "min_n_levels",
        "filter_role", "h1_configuration_reference",
        "h1_inputs_table_folder", "description"
      ) %in% base::colnames(res)
    )
  )

  testthat::expect_type(dplyr::pull(res, "target_n_grains"), "double")

  testthat::expect_equal(dplyr::pull(res, "min_n_grains"), c(25, 150))
})

testthat::test_that("load_pollen_count_filters() reads the project registry", {
  res <-
    load_pollen_count_filters(
      here::here("R", "analyses", "00_profiles", "pollen_count_filters.csv")
    )

  data_canonical <-
    dplyr::filter(res, .data[["filter_role"]] == "canonical")

  testthat::expect_equal(base::nrow(data_canonical), 1L)

  testthat::expect_equal(
    dplyr::pull(data_canonical, "pollen_count_filter_id"),
    "target_150_min_25"
  )

  testthat::expect_equal(dplyr::pull(data_canonical, "min_n_grains"), 25)

  testthat::expect_equal(dplyr::pull(data_canonical, "target_n_grains"), 150)

  data_strict <-
    dplyr::filter(
      res,
      .data[["pollen_count_filter_id"]] == "target_300_min_150"
    )

  testthat::expect_equal(dplyr::pull(data_strict, "min_n_grains"), 150)

  testthat::expect_equal(dplyr::pull(data_strict, "target_n_grains"), 300)

  testthat::expect_equal(
    dplyr::pull(data_strict, "h1_configuration_reference"),
    "human_proxy_h1_pollen_target_300_min_150"
  )
})

testthat::test_that("canonical registry row equals filter defaults", {
  data_canonical <-
    load_pollen_count_filters(
      here::here("R", "analyses", "00_profiles", "pollen_count_filters.csv")
    ) |>
    dplyr::filter(.data[["filter_role"]] == "canonical")

  list_defaults <-
    base::formals(filter_all_data)

  vec_settings <-
    c(
      "min_n_grains", "target_n_grains", "percentage_samples",
      "maximum_age_extrapolation", "min_n_levels"
    )

  vec_registry <-
    data_canonical |>
    dplyr::select(dplyr::all_of(vec_settings)) |>
    base::unlist()

  vec_default <-
    purrr::map_dbl(
      vec_settings,
      ~ base::eval(list_defaults[[.x]])
    ) |>
    rlang::set_names(vec_settings)

  testthat::expect_equal(vec_registry, vec_default)
})

testthat::test_that("load_pollen_count_filters() validates the path", {
  testthat::expect_error(
    load_pollen_count_filters(path = 1),
    regexp = "path"
  )

  testthat::expect_error(
    load_pollen_count_filters(path = base::tempfile(fileext = ".csv")),
    regexp = "path"
  )
})

testthat::test_that("load_pollen_count_filters() rejects invalid rows", {
  data_valid <-
    build_pollen_count_filters_fixture()

  list_invalid <-
    list(
      missing_column = dplyr::select(data_valid, -"min_n_levels"),
      duplicated_id = dplyr::mutate(
        data_valid,
        pollen_count_filter_id = "target_150_min_25"
      ),
      duplicated_reference = dplyr::mutate(
        data_valid,
        h1_configuration_reference = "human_proxy_h1"
      ),
      negative_count = dplyr::mutate(data_valid, min_n_grains = c(-1, 150)),
      minimum_above_target = dplyr::mutate(
        data_valid,
        min_n_grains = c(200, 150)
      ),
      percentage_out_of_range = dplyr::mutate(
        data_valid,
        percentage_samples = c(50, 150)
      ),
      unknown_role = dplyr::mutate(
        data_valid,
        filter_role = c("canonical", "variant")
      ),
      two_canonical = dplyr::mutate(data_valid, filter_role = "canonical"),
      missing_value = dplyr::mutate(data_valid, target_n_grains = c(150, NA))
    )

  purrr::walk(
    .x = list_invalid,
    .f = ~ {
      path_registry <-
        base::tempfile(fileext = ".csv")

      readr::write_csv(.x, path_registry)

      testthat::expect_error(
        load_pollen_count_filters(path_registry),
        regexp = "[Pp]ollen-count filter"
      )
    }
  )
})

testthat::test_that("load_pollen_count_filters() accepts a single row", {
  path_registry <-
    base::tempfile(fileext = ".csv")

  build_pollen_count_filters_fixture() |>
    dplyr::slice(1L) |>
    readr::write_csv(path_registry)

  res <-
    load_pollen_count_filters(path_registry)

  testthat::expect_equal(base::nrow(res), 1L)
})
