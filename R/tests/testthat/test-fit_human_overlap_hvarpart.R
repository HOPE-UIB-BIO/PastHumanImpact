testthat::test_that("fit_human_overlap_hvarpart() fractions sum to R2", {
  set.seed(900723)

  data_fit <-
    build_human_overlap_fixture(n_rows = 30L)

  res <-
    fit_human_overlap_hvarpart(
      data_source = data_fit,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = c("clim_a", "clim_b")
      )
    )

  testthat::expect_named(
    res,
    c("overlap_hvarpart", "total_adjusted_r_squared", "predictor_groups")
  )

  testthat::expect_identical(
    res[["predictor_groups"]],
    c("demography", "land_use", "climate")
  )

  data_fractions <-
    summarise_hvarpart_commonality_fractions(
      data_fits = tibble::tibble(
        dataset_id = "a",
        result = base::list(res)
      ),
      id_columns = "dataset_id",
      fit_element = "overlap_hvarpart"
    )

  testthat::expect_equal(base::nrow(data_fractions), 7L)

  testthat::expect_equal(
    base::sum(dplyr::pull(data_fractions, "fraction")),
    res[["total_adjusted_r_squared"]],
    tolerance = 1e-3
  )

  rda_full <-
    vegan::rda(
      X = base::as.matrix(data_fit[c("y_1", "y_2", "y_3")]),
      Y = base::as.matrix(
        data_fit[c("demography", "land_use", "clim_a", "clim_b")]
      ),
      scale = TRUE
    )

  testthat::expect_equal(
    res[["total_adjusted_r_squared"]],
    vegan::RsquareAdj(rda_full)[["adj.r.squared"]],
    tolerance = 1e-10
  )
})

testthat::test_that("fit_human_overlap_hvarpart() handles exact collinearity", {
  set.seed(900723)

  data_fit <-
    build_human_overlap_fixture(n_rows = 30L, land_use_mode = "linear")

  res <-
    fit_human_overlap_hvarpart(
      data_source = data_fit,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = c("clim_a", "clim_b")
      )
    )

  data_fractions <-
    summarise_hvarpart_commonality_fractions(
      data_fits = tibble::tibble(
        dataset_id = "a",
        result = base::list(res)
      ),
      id_columns = "dataset_id",
      fit_element = "overlap_hvarpart"
    )

  vec_unique <-
    data_fractions |>
    dplyr::filter(
      .data[["groups"]] %in% c("demography", "land_use")
    ) |>
    dplyr::pull("fraction")

  value_common <-
    data_fractions |>
    dplyr::filter(.data[["groups"]] == "demography&land_use") |>
    dplyr::pull("fraction")

  testthat::expect_length(vec_unique, 2L)

  testthat::expect_true(base::all(base::abs(vec_unique) <= 1e-4))

  testthat::expect_true(value_common > 0.01)
})

testthat::test_that("fit_human_overlap_hvarpart() near-collinear is small", {
  set.seed(900723)

  data_fit <-
    build_human_overlap_fixture(n_rows = 200L, land_use_mode = "near_linear")

  res <-
    fit_human_overlap_hvarpart(
      data_source = data_fit,
      response_vars = c("y_1", "y_2", "y_3"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = c("clim_a", "clim_b")
      )
    )

  data_fractions <-
    summarise_hvarpart_commonality_fractions(
      data_fits = tibble::tibble(
        dataset_id = "a",
        result = base::list(res)
      ),
      id_columns = "dataset_id",
      fit_element = "overlap_hvarpart"
    )

  vec_unique <-
    data_fractions |>
    dplyr::filter(
      .data[["groups"]] %in% c("demography", "land_use")
    ) |>
    dplyr::pull("fraction")

  testthat::expect_true(base::all(base::abs(vec_unique) < 0.01))
})

testthat::test_that("fit_human_overlap_hvarpart() validates inputs", {
  set.seed(900723)

  data_fit <-
    build_human_overlap_fixture(n_rows = 20L)

  testthat::expect_error(
    fit_human_overlap_hvarpart(
      data_source = data_fit,
      response_vars = c("y_1", "y_2"),
      predictor_vars = list(demography = "demography")
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    fit_human_overlap_hvarpart(
      data_source = data_fit,
      response_vars = c("y_1", "y_2"),
      predictor_vars = list(
        demography = "demography",
        land_use = "demography"
      )
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    fit_human_overlap_hvarpart(
      data_source = data_fit,
      response_vars = c("y_1", "missing"),
      predictor_vars = list(demography = "demography", land_use = "land_use")
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    fit_human_overlap_hvarpart(
      data_source = data_fit,
      response_vars = "y_1",
      predictor_vars = list("demography", "land_use")
    ),
    regexp = "contract"
  )
})

testthat::test_that("fit_human_overlap_hvarpart() stops on a dropped group", {
  set.seed(900723)

  data_fit <-
    build_human_overlap_fixture(n_rows = 20L, land_use_mode = "constant")

  testthat::expect_error(
    fit_human_overlap_hvarpart(
      data_source = data_fit,
      response_vars = c("y_1", "y_2"),
      predictor_vars = list(
        demography = "demography",
        land_use = "land_use",
        climate = "clim_a"
      )
    ),
    regexp = "predictor group"
  )
})

testthat::test_that("fit_human_overlap_hvarpart() stops on missing values", {
  set.seed(900723)

  data_fit <-
    build_human_overlap_fixture(n_rows = 20L) |>
    dplyr::mutate(
      demography = dplyr::if_else(
        dplyr::row_number() == 1L,
        NA_real_,
        .data[["demography"]]
      )
    )

  testthat::expect_error(
    fit_human_overlap_hvarpart(
      data_source = data_fit,
      response_vars = c("y_1", "y_2"),
      predictor_vars = list(demography = "demography", land_use = "land_use")
    ),
    regexp = "missing"
  )
})
