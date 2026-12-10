testthat::test_that("summarise_human_overlap_fractions() summarises groups", {
  data_categories <-
    tibble::tibble(
      region = c("a", "a", "a", "b", "b"),
      climatezone = c("x", "x", "y", "x", "x"),
      demography_unique = c(0.1, 0.2, -0.3, 0.0, 0.4),
      land_use_unique = 0.01,
      demography_land_use = c(0.2, 0.2, 0.2, 0.1, 0.1),
      demography_climate = 0,
      land_use_climate = 0,
      demography_land_use_climate = 0,
      human_structure = 0,
      climate_unique = 0.3,
      climate_structure = 0,
      structure_unique = 0.05
    ) |>
    dplyr::mutate(
      total_fraction = .data[["demography_unique"]] +
        .data[["land_use_unique"]] + .data[["demography_land_use"]] +
        .data[["climate_unique"]] + .data[["structure_unique"]],
      demography_marginal = .data[["demography_unique"]] +
        .data[["demography_land_use"]],
      land_use_marginal = .data[["land_use_unique"]] +
        .data[["demography_land_use"]],
      human_joint = .data[["demography_unique"]] +
        .data[["land_use_unique"]] + .data[["demography_land_use"]],
      human_common = .data[["demography_land_use"]],
      overlap_share = dplyr::if_else(
        .data[["human_joint"]] > 0,
        .data[["human_common"]] / .data[["human_joint"]],
        NA_real_
      )
    )

  res <-
    summarise_human_overlap_fractions(
      data_categories = data_categories,
      group_columns = "region",
      strata_columns = "climatezone",
      n_bootstrap = 200L,
      seed = 900723L
    )

  testthat::expect_named(
    res,
    c(
      "region", "quantity", "n_units", "n_defined", "mean", "lwr_95",
      "upr_95", "median", "lwr_50", "upr_50", "n_negative", "n_bootstrap"
    )
  )

  testthat::expect_equal(base::nrow(res), 2L * 16L)

  data_a_demography <-
    res |>
    dplyr::filter(
      .data[["region"]] == "a",
      .data[["quantity"]] == "demography_unique"
    )

  testthat::expect_equal(dplyr::pull(data_a_demography, "n_units"), 3L)

  testthat::expect_equal(
    dplyr::pull(data_a_demography, "mean"),
    0,
    tolerance = 1e-12
  )

  testthat::expect_equal(dplyr::pull(data_a_demography, "median"), 0.1)

  testthat::expect_equal(dplyr::pull(data_a_demography, "n_negative"), 1L)

  testthat::expect_true(
    dplyr::pull(data_a_demography, "lwr_95") <=
      dplyr::pull(data_a_demography, "mean") &&
      dplyr::pull(data_a_demography, "upr_95") >=
        dplyr::pull(data_a_demography, "mean")
  )

  data_a_share <-
    res |>
    dplyr::filter(
      .data[["region"]] == "a",
      .data[["quantity"]] == "overlap_share"
    )

  testthat::expect_equal(
    dplyr::pull(data_a_share, "mean"),
    0.6 / (0.6 + 0.03 + 0.0),
    tolerance = 1e-12
  )

  testthat::expect_equal(dplyr::pull(data_a_share, "n_defined"), 2L)

  vec_mean_additive <-
    res |>
    dplyr::filter(
      .data[["region"]] == "b",
      .data[["quantity"]] %in% c(
        "demography_unique", "land_use_unique", "demography_land_use",
        "demography_climate", "land_use_climate",
        "demography_land_use_climate", "human_structure", "climate_unique",
        "climate_structure", "structure_unique"
      )
    ) |>
    dplyr::pull("mean")

  testthat::expect_equal(
    base::sum(vec_mean_additive),
    res |>
      dplyr::filter(
        .data[["region"]] == "b",
        .data[["quantity"]] == "total_fraction"
      ) |>
      dplyr::pull("mean"),
    tolerance = 1e-12
  )
})

testthat::test_that("summarise_human_overlap_fractions() is reproducible", {
  set.seed(900723)

  data_categories <-
    tibble::tibble(
      region = "a",
      age = base::seq_len(12L),
      demography_unique = stats::rnorm(12L, mean = 0.1, sd = 0.05),
      land_use_unique = stats::rnorm(12L, mean = 0.1, sd = 0.05),
      demography_land_use = 0.1,
      demography_climate = 0,
      land_use_climate = 0,
      demography_land_use_climate = 0,
      human_structure = 0,
      climate_unique = 0.2,
      climate_structure = 0,
      structure_unique = 0
    ) |>
    dplyr::mutate(
      total_fraction = .data[["demography_unique"]] +
        .data[["land_use_unique"]] + 0.3,
      demography_marginal = .data[["demography_unique"]] + 0.1,
      land_use_marginal = .data[["land_use_unique"]] + 0.1,
      human_joint = .data[["demography_unique"]] +
        .data[["land_use_unique"]] + 0.1,
      human_common = 0.1,
      overlap_share = 0.1 / .data[["human_joint"]]
    )

  res_first <-
    summarise_human_overlap_fractions(
      data_categories = data_categories,
      group_columns = "region",
      strata_columns = "region",
      order_column = "age",
      block_length = 3L,
      n_bootstrap = 100L,
      seed = 1234L
    )

  res_second <-
    summarise_human_overlap_fractions(
      data_categories = data_categories,
      group_columns = "region",
      strata_columns = "region",
      order_column = "age",
      block_length = 3L,
      n_bootstrap = 100L,
      seed = 1234L
    )

  testthat::expect_identical(res_first, res_second)

  testthat::expect_true(
    base::all(dplyr::pull(res_first, "n_bootstrap") == 100L)
  )
})

testthat::test_that("summarise_human_overlap_fractions() flags fixed draws", {
  data_categories <-
    build_overlap_category_fixture() |>
    dplyr::mutate(
      region = c("a", "a", "b", "b", "b"),
      age = c(1, 2, 1, 2, 3)
    )

  res <-
    summarise_human_overlap_fractions(
      data_categories = data_categories,
      group_columns = "region",
      strata_columns = "region",
      order_column = "age",
      block_length = 3L,
      n_bootstrap = 50L,
      seed = 900723L
    )

  data_fixed <-
    res |>
    dplyr::filter(.data[["region"]] == "a")

  testthat::expect_true(
    base::all(base::is.na(dplyr::pull(data_fixed, "lwr_95")))
  )

  testthat::expect_true(
    base::all(base::is.na(dplyr::pull(data_fixed, "upr_95")))
  )

  testthat::expect_true(
    base::all(base::is.finite(dplyr::pull(data_fixed, "mean")))
  )

  data_varying <-
    summarise_human_overlap_fractions(
      data_categories = data_categories,
      group_columns = "region",
      strata_columns = "region",
      order_column = "age",
      block_length = 1L,
      n_bootstrap = 50L,
      seed = 900723L
    ) |>
    dplyr::filter(
      .data[["region"]] == "a",
      .data[["quantity"]] == "demography_unique"
    )

  testthat::expect_lt(
    dplyr::pull(data_varying, "lwr_95"),
    dplyr::pull(data_varying, "upr_95")
  )
})

testthat::test_that("summarise_human_overlap_fractions() validates inputs", {
  data_categories <-
    tibble::tibble(region = "a", demography_unique = 0.1)

  testthat::expect_error(
    summarise_human_overlap_fractions(
      data_categories = data_categories,
      group_columns = "region"
    ),
    regexp = "contract"
  )

  testthat::expect_error(
    summarise_human_overlap_fractions(
      data_categories = data_categories,
      group_columns = base::character()
    ),
    regexp = "contract"
  )
})
