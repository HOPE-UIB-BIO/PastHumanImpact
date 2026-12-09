testthat::test_that("classify_human_overlap_fractions() maps four groups", {
  vec_groups <-
    c(
      "demography", "land_use", "climate", "time",
      "demography&land_use", "demography&climate", "demography&time",
      "land_use&climate", "land_use&time", "climate&time",
      "demography&land_use&climate", "demography&land_use&time",
      "demography&climate&time", "land_use&climate&time",
      "demography&land_use&climate&time"
    )

  vec_values <-
    c(
      0.01, 0.02, 0.10, 0.05,
      0.20, 0.03, 0.004,
      -0.02, 0.006, 0.07,
      0.04, 0.008,
      0.001, 0.002,
      0.009
    )

  data_commonality <-
    tibble::tibble(
      dataset_id = "a",
      groups = vec_groups,
      fraction = vec_values,
      total_fraction = base::sum(vec_values)
    )

  res <-
    classify_human_overlap_fractions(
      data_commonality = data_commonality,
      id_columns = "dataset_id",
      structure_group = "time"
    )

  testthat::expect_named(
    res,
    c(
      "dataset_id", "has_structure", "n_fractions",
      "demography_unique", "land_use_unique", "demography_land_use",
      "demography_climate", "land_use_climate",
      "demography_land_use_climate", "human_structure", "climate_unique",
      "climate_structure", "structure_unique", "total_fraction",
      "demography_marginal", "land_use_marginal", "human_joint",
      "human_common", "overlap_share"
    )
  )

  testthat::expect_equal(base::nrow(res), 1L)

  testthat::expect_true(dplyr::pull(res, "has_structure"))

  testthat::expect_equal(dplyr::pull(res, "n_fractions"), 15L)

  testthat::expect_equal(dplyr::pull(res, "demography_unique"), 0.01)

  testthat::expect_equal(dplyr::pull(res, "land_use_unique"), 0.02)

  testthat::expect_equal(dplyr::pull(res, "demography_land_use"), 0.20)

  testthat::expect_equal(dplyr::pull(res, "demography_climate"), 0.03)

  testthat::expect_equal(dplyr::pull(res, "land_use_climate"), -0.02)

  testthat::expect_equal(
    dplyr::pull(res, "demography_land_use_climate"),
    0.04
  )

  testthat::expect_equal(
    dplyr::pull(res, "human_structure"),
    0.004 + 0.006 + 0.008 + 0.001 + 0.002 + 0.009,
    tolerance = 1e-12
  )

  testthat::expect_equal(dplyr::pull(res, "climate_unique"), 0.10)

  testthat::expect_equal(dplyr::pull(res, "climate_structure"), 0.07)

  testthat::expect_equal(dplyr::pull(res, "structure_unique"), 0.05)

  testthat::expect_equal(
    dplyr::pull(res, "demography_marginal"),
    0.01 + 0.20 + 0.03 + 0.004 + 0.04 + 0.008 + 0.001 + 0.009,
    tolerance = 1e-12
  )

  testthat::expect_equal(
    dplyr::pull(res, "human_common"),
    0.20 + 0.04 + 0.008 + 0.009,
    tolerance = 1e-12
  )

  value_joint <-
    base::sum(vec_values) - 0.10 - 0.05 - 0.07

  testthat::expect_equal(
    dplyr::pull(res, "human_joint"),
    value_joint,
    tolerance = 1e-12
  )

  testthat::expect_equal(
    dplyr::pull(res, "overlap_share"),
    (0.20 + 0.04 + 0.008 + 0.009) / value_joint,
    tolerance = 1e-12
  )

  vec_additive <-
    res |>
    dplyr::select(
      "demography_unique":"structure_unique"
    ) |>
    base::unlist()

  testthat::expect_equal(
    base::sum(vec_additive),
    dplyr::pull(res, "total_fraction"),
    tolerance = 1e-12
  )
})

testthat::test_that("classify_human_overlap_fractions() fills absent groups", {
  data_commonality <-
    tibble::tibble(
      region = "Europe",
      age = 2000,
      groups = c(
        "demography", "land_use", "climate", "demography&land_use",
        "demography&climate", "land_use&climate",
        "demography&land_use&climate"
      ),
      fraction = c(0.01, 0.02, 0.1, 0.2, 0.03, 0.04, 0.05),
      total_fraction = 0.45
    )

  res <-
    classify_human_overlap_fractions(
      data_commonality = data_commonality,
      id_columns = c("region", "age"),
      structure_group = "space"
    )

  testthat::expect_false(dplyr::pull(res, "has_structure"))

  testthat::expect_equal(dplyr::pull(res, "human_structure"), 0)

  testthat::expect_equal(dplyr::pull(res, "structure_unique"), 0)

  testthat::expect_equal(dplyr::pull(res, "climate_structure"), 0)

  testthat::expect_equal(dplyr::pull(res, "n_fractions"), 7L)
})

testthat::test_that("classify_human_overlap_fractions() sets undefined share", {
  data_commonality <-
    tibble::tibble(
      dataset_id = "a",
      groups = c(
        "demography", "land_use", "climate", "demography&land_use",
        "demography&climate", "land_use&climate",
        "demography&land_use&climate"
      ),
      fraction = c(-0.05, -0.02, 0.3, 0.01, 0.01, 0.01, 0.01),
      total_fraction = 0.27
    )

  res <-
    classify_human_overlap_fractions(
      data_commonality = data_commonality,
      id_columns = "dataset_id",
      structure_group = "time"
    )

  testthat::expect_true(dplyr::pull(res, "human_joint") < 0)

  testthat::expect_true(base::is.na(dplyr::pull(res, "overlap_share")))
})

testthat::test_that("classify_human_overlap_fractions() rejects bad input", {
  data_unknown <-
    tibble::tibble(
      dataset_id = "a",
      groups = c("demography", "human"),
      fraction = c(0.1, 0.2),
      total_fraction = 0.3
    )

  testthat::expect_error(
    classify_human_overlap_fractions(
      data_commonality = data_unknown,
      id_columns = "dataset_id",
      structure_group = "time"
    ),
    regexp = "unknown"
  )

  testthat::expect_error(
    classify_human_overlap_fractions(
      data_commonality = dplyr::select(data_unknown, -"fraction"),
      id_columns = "dataset_id",
      structure_group = "time"
    ),
    regexp = "contract"
  )
})

testthat::test_that("classify_human_overlap_fractions() keeps zero rows", {
  data_empty <-
    tibble::tibble(
      dataset_id = base::character(),
      groups = base::character(),
      fraction = base::numeric(),
      total_fraction = base::numeric()
    )

  res <-
    classify_human_overlap_fractions(
      data_commonality = data_empty,
      id_columns = "dataset_id",
      structure_group = "time"
    )

  testthat::expect_equal(base::nrow(res), 0L)

  testthat::expect_true("overlap_share" %in% base::colnames(res))
})
